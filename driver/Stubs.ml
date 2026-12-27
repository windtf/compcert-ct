(* *********************************************************************)
(*                                                                     *)
(*              The Compcert verified compiler                         *)
(*                                                                     *)
(* *********************************************************************)

(* Compiling only the functions that the inlining table is about (-fstubs).

   This works on the preprocessed text, before it is parsed.  It keeps the body
   of a function if the table has an entry for the function, or lists a call to
   it that is inlined.  It turns every other definition of a function into a
   declaration, by a semicolon in the place of its body.

   GCC has words and attributes that CompCert has no meaning for, such as those
   for a vector type or a variable for each thread.  Declarations with one of
   them are left out, and so is a declaration that mentions a type that was left
   out.  A function with one of them gives an error, and so does a function that
   needs what was left out.

   Everything else stays as it is and where it is, so that a comparison of the
   two texts shows all that was done. *)

open Lexing
open !Pre_parser

let destination : string option ref = ref None

(* The words that GCC knows and CompCert does not *)
let foreign_words =
  [ "__thread"; "_Thread_local"; "__int128"; "__int128_t"; "__uint128_t";
    "__float128"; "__float80"; "__bf16"; "_Float16"; "_Float32"; "_Float64";
    "_Float128"; "_Float32x"; "_Float64x"; "_Decimal32"; "_Decimal64";
    "_Decimal128"; "_BitInt"; "__typeof__"; "__typeof"; "typeof"; "__auto_type" ]

(* The attributes that CompCert does not know, but that do not change what a
   program means: they say what GCC may assume, when it should warn, or which
   code it should make.  Any other counts as a foreign word. *)
let hints =
  [ "access"; "alloc_align"; "alloc_size"; "always_inline"; "artificial"; "cold";
    "const"; "deprecated"; "flatten"; "format"; "format_arg"; "gnu_inline"; "hot"; "leaf";
    "malloc"; "may_alias"; "nonnull"; "nonstring"; "nothrow"; "pure";
    "returns_nonnull"; "sentinel"; "target"; "visibility"; "warn_unused_result";
    "weak" ]

(* The functions with an entry in the table, and those that it inlines *)
let read_table file =
  let entries = Hashtbl.create 100 and inlined = Hashtbl.create 100 in
  let ic = open_in file in
  begin try while true do
    match String.split_on_char '\t' (input_line ic) with
    | _ :: "function" :: name :: _ ->
        Hashtbl.replace entries (Inliningaux.source_name name) ()
    | _ :: "inlined" :: name :: _ ->
        Hashtbl.replace inlined (Inliningaux.source_name name) ()
    | _ -> ()
  done with End_of_file -> close_in ic end;
  (entries, inlined)

(* A token, with the number of brackets around it and the place of its end *)
type lexeme = { token : token; depth : int; stop : int }

(* A declaration or definition: where it begins, its tokens without those of a
   function's body, where the body begins, and the tokens in it *)
type item = {
  start : int; lexemes : lexeme list; body : int option; inside : lexeme list
}

let items filename text =
  let lexbuf = Lexing.from_string text in
  lexbuf.lex_curr_p <- { lexbuf.lex_curr_p with pos_fname = filename; pos_lnum = 1 };
  let next depth =
    let token =
      if lexbuf.lex_curr_p.pos_cnum = lexbuf.lex_curr_p.pos_bol
      then Lexer.initial_linebegin lexbuf
      else Lexer.initial lexbuf in
    { token; depth; stop = Lexing.lexeme_end lexbuf } in
  let rec body seen depth =
    let l = next depth in
    match l.token with
    | EOF -> (List.rev seen, l.stop)
    | RBRACE _ when depth = 1 -> (List.rev seen, l.stop)
    | LPAREN _ | LBRACE _ | LBRACK _ -> body (l :: seen) (depth + 1)
    | RPAREN _ | RBRACE _ | RBRACK _ -> body (l :: seen) (depth - 1)
    | _ -> body (l :: seen) depth in
  (* [declarator]: there was a '(' that belongs to the declared name, so that
     '{' begins a function's body and not the members of a type *)
  let rec item start seen declarator previous depth =
    let l = next depth in
    let more ?(declarator = declarator) depth =
      item start (l :: seen) declarator (Some l.token) depth in
    let whole = { start; lexemes = List.rev (l :: seen); body = None; inside = [] } in
    match l.token with
    | EOF -> (whole, None)
    | PRAGMA _ when seen = [] -> (whole, Some l.stop)
    | SEMICOLON _ when depth = 0 -> (whole, Some l.stop)
    | LBRACE _ when depth = 0 && declarator ->
        let (inside, stop) = body [] 1 in
        ({ start; lexemes = List.rev seen; body = Some (l.stop - 1); inside },
         Some stop)
    | EQ _ when depth = 0 -> more ~declarator:false depth
    | LPAREN _ when depth = 0 ->
        let attribute =
          match previous with
          | Some (ATTRIBUTE _ | ALIGNAS _ | PACKED _ | ASM _) -> true
          | _ -> false in
        more ~declarator:(declarator || not attribute) 1
    | LPAREN _ | LBRACE _ | LBRACK _ -> more (depth + 1)
    | RPAREN _ | RBRACE _ | RBRACK _ -> more (depth - 1)
    | _ -> more depth in
  let rec all start =
    match item start [] false None 0 with
    | (i, Some stop) -> i :: all stop
    | (i, None) -> [i] in
  all 0

(* The foreign words in a list of tokens.  In  __attribute__ ((a, b(c)))  the
   names of attributes stand two levels deeper than the first word. *)
let foreign lexemes =
  let rec find attributes = function
    | [] -> []
    | l :: rest ->
        let attributes = if l.depth < attributes then max_int else attributes in
        match l.token with
        | ATTRIBUTE _ ->
            find (l.depth + 1) (match rest with _ :: r -> r | [] -> [])
        | ASM _ when l.depth = 0 -> "asm" :: find attributes rest
        | PRE_NAME id when List.mem id foreign_words -> id :: find attributes rest
        | PRE_NAME id when attributes < max_int && l.depth = attributes + 1 ->
            let name = Cutil.normalize_attrname id in
            if List.mem name hints || List.mem_assoc name C2C.attributes
            then find attributes rest
            else id :: find attributes rest
        | _ -> find attributes rest in
  find max_int lexemes

let rec first_name = function
  | { token = PRE_NAME id; _ } :: _ -> Some id
  | _ :: rest -> first_name rest
  | [] -> None

(* The name of a function that is defined or declared: what stands before the
   first '(' that does not belong to an attribute, or the first name in it, as
   in  int ( *f(void))[3] *)
let rec function_name = function
  | { token = (ATTRIBUTE _ | ALIGNAS _ | PACKED _ | ASM _); _ } :: rest ->
      let rec after = function
        | { token = RPAREN _; depth = 1; _ } :: rest -> rest
        | _ :: rest -> after rest
        | [] -> [] in
      function_name (after rest)
  | { token = PRE_NAME _; _ } :: { token = LPAREN _; depth = 0; _ }
      :: ({ token = STAR _; _ } :: _ as inside)
  | { token = LPAREN _; depth = 0; _ } :: inside ->
      first_name inside
  | { token = PRE_NAME id; _ } :: { token = LPAREN _; depth = 0; _ } :: _ ->
      Some id
  | _ :: rest -> function_name rest
  | [] -> None

(* The types and the variables that a declaration may declare *)
let rec declared_names = function
  | { token = (STRUCT _ | UNION _ | ENUM _); _ } :: { token = PRE_NAME id; _ }
      :: ({ token = LBRACE _; _ } :: _ as rest)
  | { token = PRE_NAME id; depth = 0; _ }
      :: ({ token = (SEMICOLON _ | COMMA _ | LBRACK _ | EQ _ | ATTRIBUTE _
                    | ASM _); _ } :: _ as rest) ->
      id :: declared_names rest
  | _ :: rest -> declared_names rest
  | [] -> []

let mentions names i =
  List.exists (fun l ->
    match l.token with PRE_NAME id -> Hashtbl.mem names id | _ -> false)
    i.lexemes

(* Overwrites a part of the text with spaces, but not the ends of lines and the
   lines of the preprocessor, which say where the text after them is from *)
let blank text start stop =
  let marker = ref false in
  for i = start to stop - 1 do
    if i > 0 && Bytes.get text (i - 1) = '\n' then
      marker := i + 2 < stop && Bytes.get text i = '#' && Bytes.get text (i + 1) = ' ';
    if not !marker && Bytes.get text i <> '\n' then Bytes.set text i ' '
  done

let select filename text =
  match !Clflags.option_finline_table with
  | None ->
      Diagnostics.fatal_error Diagnostics.no_loc "-fstubs needs -finline-table"
  | Some table ->
      let (entries, inlined) = read_table table in
      (* What is wrong in the text that is left will be reported again *)
      let all = Diagnostics.quietly (fun () -> items filename text) in
      let result = Bytes.of_string text in
      let types = Hashtbl.create 100 and others = Hashtbl.create 100 in
      let defined = Hashtbl.create 100 in
      let stop_of i rest =
        match rest with [] -> String.length text | next :: _ -> next.start in
      let rec go = function
        | [] -> ()
        | i :: rest ->
            let names =
              match function_name i.lexemes with Some n -> [n] | None -> [] in
            let named table = List.exists (Hashtbl.mem table) names in
            if i.body <> None && (named entries || named inlined) then begin
              List.iter (fun n -> Hashtbl.replace defined n ()) names;
              List.iter (fun word ->
                Diagnostics.error Diagnostics.no_loc
                  "function '%s' uses '%s'" (String.concat "" names) word)
                (List.sort_uniq compare (foreign (i.lexemes @ i.inside)))
            end else if foreign i.lexemes <> [] || mentions types i
                    || named others
                    || List.exists (Hashtbl.mem others) (declared_names i.lexemes)
            then begin
              let is_type =
                List.exists (fun l ->
                  l.depth = 0 && match l.token with
                  | TYPEDEF _ | LBRACE _ -> true | _ -> false) i.lexemes in
              List.iter (fun n -> Hashtbl.replace (if is_type then types else others) n ())
                (names @ declared_names i.lexemes);
              blank result i.start (stop_of i rest)
            end else begin match i.body with
              | Some b ->
                  blank result b (stop_of i rest);
                  Bytes.set result b ';'
              | None -> ()
            end;
            go rest in
      go all;
      Hashtbl.iter (fun f () ->
        if not (Hashtbl.mem defined f) then
          Diagnostics.error Diagnostics.no_loc
            "the inlining table has an entry for '%s', which is not defined" f)
        entries;
      Diagnostics.check_errors ();
      Cleanup.roots := Some (Hashtbl.mem entries);
      let result = Bytes.to_string result in
      begin match !destination with
      | None -> ()
      | Some file ->
          let oc = open_out_bin file in output_string oc result; close_out oc
      end;
      result
