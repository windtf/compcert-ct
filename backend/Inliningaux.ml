(* *********************************************************************)
(*                                                                     *)
(*              The Compcert verified compiler                         *)
(*                                                                     *)
(*          Xavier Leroy, INRIA Paris-Rocquencourt                     *)
(*                                                                     *)
(*  Copyright Institut National de Recherche en Informatique et en     *)
(*  Automatique.  All rights reserved.  This file is distributed       *)
(*  under the terms of the INRIA Non-Commercial License Agreement.     *)
(*                                                                     *)
(* *********************************************************************)

open AST
open Camlcoq
open Datatypes
open FSetAVL
open Maps
open Op
open Ordered
open !RTL

module PSet = Make(OrderedPositive)

(** ** Inlining by a table (option [-finline-table]) *)

(* What the table says about one call *)
type decision = {
  d_callee : string;
  d_file : string;
  d_line : int;
  d_column : int;
  d_inlined : decision list option;
    (* the calls in the inlined copy, or [None] if the call stays *)
}

(* A call in the source: its file and line, its position in the preprocessed
   text, and which of the [s_count] calls to the same function on that line it
   is *)
type site = {
  s_file : string; s_line : int; s_pos : int; s_index : int; s_count : int
}

let fields = String.split_on_char '\t'

let error_in_table file text =
  Diagnostics.fatal_error Diagnostics.no_loc
    "%s: not a line of an inlining table: '%s'" file text

(* The name in the source.  GCC names a version that it made of [f] like
   [f.constprop.0]. *)
let source_name s =
  match String.index_opt s '.' with None -> s | Some i -> String.sub s 0 i

(* The table: for each function, the calls that it contains.  All versions of
   one function go together. *)
let read_table file =
  let table = Hashtbl.create 100 and depth = ref 0 in
  let ic = open_in file in
  let rec lines acc =
    match input_line ic with
    | l -> lines (l :: acc)
    | exception End_of_file -> close_in ic; List.rev acc in
  let entry l =
    match fields l with
    | [d; what; name; file; line; column] ->
        begin try (int_of_string d, what, source_name name, file, line, column)
        with Failure _ -> error_in_table file l end
    | _ -> error_in_table file l in
  (* the calls at depth [n], and the entries after them *)
  let rec calls n = function
    | (d, what, name, file, line, column) :: rest when d = n ->
        depth := max !depth n;
        let (copy, rest) =
          match what with
          | "inlined" -> let (l, rest) = calls (n + 1) rest in (Some l, rest)
          | _ -> (None, rest) in
        let (others, rest) = calls n rest in
        ({ d_callee = name; d_file = file; d_line = int_of_string line;
           d_column = int_of_string column; d_inlined = copy } :: others, rest)
    | rest -> ([], rest) in
  let rec functions = function
    | [] -> ()
    | (0, "function", name, _, _, _) :: rest ->
        let (l, rest) = calls 1 rest in
        let before = try Hashtbl.find table name with Not_found -> [] in
        Hashtbl.replace table name (before @ l);
        functions rest
    | (_, _, name, _, _, _) :: _ -> error_in_table file name in
  functions (List.map entry (lines []));
  (table, !depth)

let internal_functions (p: program) =
  List.fold_right (fun idg l ->
    match idg with
    | id, Gfun (Internal f) -> (id, f) :: l
    | _ -> l) p.prog_defs []

(* The file names of the preprocessor can contain "dir/.." *)
let normal_path p =
  let rec go acc = function
    | [] -> List.rev acc
    | "." :: l -> go acc l
    | ".." :: l when acc <> [] && List.hd acc <> ".." && List.hd acc <> "" ->
        go (List.tl acc) l
    | x :: l -> go (x :: acc) l in
  String.concat "/" (go [] (String.split_on_char '/' p))

(* The annotation that [C2C] puts before each call, for [Callsites] *)
let re_call =
  Str.regexp "#call:\\([^:]*\\):\\(.*\\):\\([0-9]+\\):\\([0-9]+\\)$"

let call_annotation = function
  | Ibuiltin(EF_debug(kind, txt, _), _, _, _) when P.to_int kind = 7 ->
      let t = extern_atom txt in
      if Str.string_match re_call t 0 then
        Some (Str.matched_group 1 t, normal_path (Str.matched_group 2 t),
              int_of_string (Str.matched_group 3 t),
              int_of_string (Str.matched_group 4 t))
      else None
  | _ -> None

(* The function that an instruction calls: [None] if it calls none, and "*" if it
   calls through a pointer *)
let called_function = function
  | Icall(_, Coq_inr id, _, _, _) | Itailcall(_, Coq_inr id, _) ->
      Some (extern_atom id)
  | Icall(_, Coq_inl _, _, _, _) | Itailcall(_, Coq_inl _, _) -> Some "*"
  | _ -> None

(* The calls in a function, in an order that annotations do not change: [RTLgen]
   numbers the instructions in the order in which it makes them *)
let calls_in (f: coq_function) =
  let calls =
    PTree.fold (fun l pc i ->
      match called_function i with
      | Some name -> (pc, name) :: l
      | None -> l) f.fn_code [] in
  List.sort (fun (p, _) (q, _) -> compare (P.to_int q) (P.to_int p)) calls

(* The place in the source of each call in a function with annotations, in the
   order of [calls_in].  The annotation of a call comes before its arguments.
   If these contain calls to the same function, then annotations and calls nest
   like parentheses. *)
let sites (f: coq_function) =
  let before = Hashtbl.create 100 and all = Hashtbl.create 100 in
  let annotations =
    PTree.fold (fun l pc i ->
      List.iter (fun s -> Hashtbl.add before s pc) (successors_instr i);
      match call_annotation i with
      | Some ((name, file, line, pos) as a) ->
          let k = (name, file, line) in
          let l' = try Hashtbl.find all k with Not_found -> [] in
          if not (List.mem pos l') then Hashtbl.replace all k (pos :: l');
          PTree.set pc a l
      | None -> l) f.fn_code PTree.empty in
  let rec search name seen nested pc =
    if Hashtbl.mem seen pc then None else
    match Hashtbl.find_opt before pc with
    | None -> None
    | Some p ->
        Hashtbl.add seen pc ();
        let up = search name seen in
        match PTree.get p annotations with
        | Some ((n, _, _, _) as a) when n = name ->
            if nested = 0 then Some a else up (nested - 1) p
        | _ ->
            match PTree.get p f.fn_code with
            | Some i when called_function i = Some name -> up (nested + 1) p
            | _ -> up nested p in
  let site (pc, name) =
    match search name (Hashtbl.create 20) 0 pc with
    | None -> None
    | Some (name, file, line, pos) ->
        let on_line =
          List.sort compare (Hashtbl.find all (name, file, line)) in
        let rec index n = function
          | p :: rest -> if p = pos then n else index (n + 1) rest
          | [] -> assert false in
        Some { s_file = file; s_line = line; s_pos = pos;
               s_index = index 0 on_line; s_count = List.length on_line } in
  List.map (fun (pc, name) -> (name, site (pc, name))) (calls_in f)

(* The same for all functions of a file; [Callsites] sets it before the program
   without annotations is compiled *)
let recorded : (ident, (string * site option) list) Hashtbl.t =
  Hashtbl.create 100

let record_sites (p: program) =
  Hashtbl.clear recorded;
  List.iter (fun (id, f) -> Hashtbl.add recorded id (sites f))
    (internal_functions p)

(* What the table says about the call to [callee] at [s], given what it says
   about the body around it: the calls in the inlined copy, or [None] to keep
   the call.  The calls on one line are told apart by their order.  If the
   table does not have as many there, all that it says about the line goes
   together, and one that is inlined is enough. *)
let decide around callee s =
  let here =
    List.filter (fun d ->
      d.d_line = s.s_line && d.d_callee = callee && d.d_file = s.s_file) around in
  let columns = List.sort_uniq compare (List.map (fun d -> d.d_column) here) in
  let here =
    if List.length columns <> s.s_count then here else
      let c = List.nth columns s.s_index in
      List.filter (fun d -> d.d_column = c) here in
  match List.filter (fun d -> d.d_inlined <> None) here with
  | [] -> None
  | l -> Some (List.concat (List.map (fun d ->
           match d.d_inlined with Some l -> l | None -> []) l))

type table = {
  t_calls : (string, decision list) Hashtbl.t;
  t_functions : (ident * coq_function) list;
  t_sites : (ident, site PTree.t) Hashtbl.t; (* filled when needed *)
}

let sites_of t id f =
  try Hashtbl.find t.t_sites id
  with Not_found ->
    let calls = calls_in f in
    let known = try Hashtbl.find recorded id with Not_found -> [] in
    if List.map snd calls <> List.map fst known then
      Diagnostics.fatal_error Diagnostics.no_loc
        "the calls in function '%s' are not known" (extern_atom id);
    let s =
      List.fold_left2 (fun s (pc, _) (_, site) ->
        match site with Some site -> PTree.set pc site s | None -> s)
        PTree.empty calls known in
    Hashtbl.add t.t_sites id s; s

(** ** The oracles of the inlining pass *)

type inlining_info = {
  call_cnt : int PTree.t; (* Count the number of direct calls to a function *)
  addr_taken : PSet.t; (* The set of globals which have their address taken *)
  depth : int; (* How deep inlined calls can nest *)
  table : table option; (* The inlining table, if one is given *)
}

let empty_inlining_info = {
  call_cnt = PTree.empty;
  addr_taken = PSet.empty;
  depth = 0;
  table = None;
}

let call_count id io =
  match PTree.get id io.call_cnt with
  | Some cnt -> cnt
  | None -> 0

let called id io =
  let call_cnt = PTree.set id (1 + call_count id io) io.call_cnt in
  { io with call_cnt = call_cnt }

let address_taken id io =
  PSet.mem id io.addr_taken

let rec used_id io ids =
  match ids with
  | [] -> io
  | id::ids ->
     used_id {io with addr_taken = PSet.add id io.addr_taken} ids

let used_in_globvar io gv =
  let used_in_init_data io = function
    | Init_addrof (id,_) -> used_id io [id]
    | _ -> io in
  List.fold_left used_in_init_data io gv.gvar_init

let fun_inline_analysis id io fn =
  let inst io nid = function
    | Iop (op, args, dest, succ) -> used_id io (globals_operation op)
    | Iload (chunk, addr, args, dest, succ)
    | Istore (chunk, addr, args, dest, succ) -> used_id io (globals_addressing addr)
    | Ibuiltin (ef, args, dest, succ) -> used_id io (globals_of_builtin_args args)
    | Icall (_, Coq_inr cid, _, _, _)
    | Itailcall (_, Coq_inr cid, _) -> called cid io
    | _ -> io in
  PTree.fold inst fn.fn_code io

(* The pass asks for the information again for each function of a program *)
let last_table = ref None

let table_analysis file (p: program) =
  match !last_table with
  | Some (p', io) when p' == p -> io
  | _ ->
      let (calls, depth) = read_table file in
      let io =
        { empty_inlining_info with
          depth = depth + 1;
          table = Some { t_calls = calls;
                         t_functions = internal_functions p;
                         t_sites = Hashtbl.create 100 } } in
      last_table := Some (p, io); io

(* Gather information about the program used for inlining heuristic *)
let heuristic_analysis (p: program) =
  if !Clflags.option_finline && !Clflags.option_finline_functions_called_once then
    List.fold_left (fun io idg ->
        match idg with
        | fid, Gfun (Internal f) -> fun_inline_analysis fid io f
        | _, Gvar gv -> used_in_globvar io gv
        | _ -> io) empty_inlining_info p.prog_defs
  else
    empty_inlining_info

let inlining_analysis (p: program) =
  match !Clflags.option_finline_table with
  | Some file -> table_analysis file p
  | None ->
      { (heuristic_analysis p) with depth = List.length (internal_functions p) }

let inlining_depth io = Nat.of_int io.depth

(* Test whether a function is static and called only once *)
let static_called_once id io =
  if !Clflags.option_finline_functions_called_once then
    C2C.atom_is_static id && call_count id io <= 1 && not (address_taken id io)
  else
    false

(* To be considered: heuristics based on size of function? *)

let should_inline (io: inlining_info) (id: ident) (f: coq_function) =
  if io.table <> None then
    not f.fn_sig.sig_cc.cc_vararg
  else if !Clflags.option_finline then begin
    match C2C.atom_inline id with
    | C2C.Inline -> true
    | C2C.Noinline -> false
    | C2C.No_specifier -> static_called_once id io
  end else
    false

(* Which function is being copied, and what is known about its calls *)
type inlining_place =
  | Heuristic of ident list
      (* the calls in which this copy lies: a function is not inlined into its
         own inlined copy *)
  | Table of table * site PTree.t * decision list
      (* where the calls of this function are, and what the table says *)

(* Dump of what is inlined, in the format of the table; the last field is the
   position of the call in the preprocessed text *)

let destination : string option ref = ref None

let print_inlining oc t id f decisions =
  let rec calls depth f id decisions =
    let s = sites_of t id f in
    let print (pc, name) =
      let site = PTree.get pc s in
      let copy =
        match PTree.get pc f.fn_code, site with
        | Some (Icall(_, Coq_inr id, _, _, _) | Itailcall(_, Coq_inr id, _)),
          Some site ->
            begin match List.assoc_opt id t.t_functions with
            | Some g when not g.fn_sig.sig_cc.cc_vararg ->
                begin match decide decisions name site with
                | Some l -> Some (id, g, l)
                | None -> None
                end
            | _ -> None
            end
        | _ -> None in
      let (file, line, pos) =
        match site with
        | Some s -> (s.s_file, s.s_line, s.s_pos)
        | None -> ("", 0, 0) in
      Printf.fprintf oc "%d\t%s\t%s\t%s\t%d\t%d\n" depth
        (match copy with None -> "called" | Some _ -> "inlined")
        name file line pos;
      match copy with
      | Some (id, g, l) -> calls (depth + 1) g id l
      | None -> () in
    List.iter print (calls_in f) in
  Printf.fprintf oc "0\tfunction\t%s\t\t\t\n" (extern_atom id);
  calls 1 f id decisions

let inlining_start io (f: coq_function) =
  match io.table with
  | None -> Heuristic []
  | Some t ->
      let (id, _) = List.find (fun (_, g) -> g == f) t.t_functions in
      let decisions =
        try Hashtbl.find t.t_calls (extern_atom id) with Not_found -> [] in
      begin match !destination with
      | None -> ()
      | Some file ->
          let first = id = fst (List.hd t.t_functions) in
          let oc = open_out_gen
            [Open_wronly; Open_creat; (if first then Open_trunc else Open_append)]
            0o666 file in
          print_inlining oc t id f decisions; close_out oc
      end;
      Table (t, sites_of t id f, decisions)

let inline_call place pc id (f: coq_function) =
  match place with
  | Heuristic ids ->
      if List.mem id ids then None else Some (Heuristic (id :: ids))
  | Table (t, sites, decisions) ->
      match PTree.get pc sites with
      | None -> None
      | Some s ->
          match decide decisions (extern_atom id) s with
          | None -> None
          | Some l -> Some (Table (t, sites_of t id f, l))
