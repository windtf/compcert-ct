(* *********************************************************************)
(*                                                                     *)
(*              The Compcert verified compiler                         *)
(*                                                                     *)
(* *********************************************************************)

(* The place in the source of each call, for the inliner (-finline-table).

   This compiles the program as far as RTL a second time, with an annotation
   before each call, and gives the result to [Inliningaux].  The program that is
   really compiled has no annotations; its RTL has the same calls in the same
   order. *)

let destination : string option ref = ref None

let print clight =
  match !destination with
  | None -> ()
  | Some file ->
      let oc = open_out file in
      PrintClight.print_program (Format.formatter_of_out_channel oc) clight;
      close_out oc

let record ast =
  let (>>=) p pass =
    match p with
    | Errors.OK p -> pass p
    | Errors.Error msg -> Errors.Error msg in
  (* The debugging information is about the other program *)
  let debug = !Debug.implem in
  Debug.implem := Debug.default_implem;
  C2C.annotate_calls := true;
  let csyntax = C2C.convertProgram ast in
  C2C.annotate_calls := false;
  Debug.implem := debug;
  let rtl =
    SimplExpr.transl_program csyntax
    >>= SimplLocals.transf_program
    >>= (fun p -> print p; Cshmgen.transl_program p)
    >>= Cminorgen.transl_program
    >>= Selection.sel_program
    >>= RTLgen.transl_program in
  match rtl with
  | Errors.OK p -> Inliningaux.record_sites p
  | Errors.Error _ -> ()  (* the real compilation reports the error *)
