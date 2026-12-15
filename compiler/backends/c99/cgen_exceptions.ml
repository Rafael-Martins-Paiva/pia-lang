type finalizer_scope = {
  frame : string;
  statements : Mir_types.mir_statement list;
}

module type S = sig
  val emit : string -> unit
  val emitf : ('a, unit, string, unit) format4 -> 'a
  val temp : string -> string
  val gen_expression : Ast.expression -> string
  val gen_match_cases : string -> string -> string -> Ast.case list -> unit
  val emit_block_value : Ast.statement list -> string -> unit
  val emit_finalizer_block : finalizer_scope -> finalizer_scope list -> unit
  val emit_return_restore : unit -> unit
  val unwind_return : finalizer_scope list -> unit
  val emit_return_cleanup : unit -> unit
  val exn_frames : unit -> string list
  val set_exn_frames : string list -> unit
  val finalizers : unit -> finalizer_scope list
  val set_finalizers : finalizer_scope list -> unit
end

module Make (P : S) = struct
  let gen_try_finally body cases finalizer =
    let result = P.temp "try_finally" in
    let frame = P.temp "exn_frame" in
    let caught = P.temp "caught" in
    let saved_exn_frames = P.exn_frames () in
    let saved_finalizers = P.finalizers () in
    let scope = { frame; statements = finalizer } in
    P.emitf "PValue %s = pia_unit();" result;
    P.emitf "PiaExnFrame %s;" frame;
    P.emitf "PValue %s = pia_unit();" caught;
    P.emitf "%s.value = pia_unit();" frame;
    P.emitf "%s.prev = pia_exn_top;" frame;
    P.emitf "pia_exn_top = &%s;" frame;
    P.emitf "if (setjmp(%s.env) == 0) {" frame;
    P.set_exn_frames (frame :: P.exn_frames ());
    P.set_finalizers (scope :: P.finalizers ());
    let inner = P.gen_expression (Ast.Try (body, cases)) in
    P.emitf "%s = %s;" result inner;
    P.set_exn_frames (match P.exn_frames () with _ :: rest -> rest | [] -> []);
    P.set_finalizers (match P.finalizers () with _ :: rest -> rest | [] -> []);
    P.emit_finalizer_block scope saved_finalizers;
    P.emit "}";
    P.emit "else {";
    P.emitf "%s = %s.value;" caught frame;
    P.emitf "pia_exn_top = %s.prev;" frame;
    P.set_exn_frames (frame :: P.exn_frames ());
    P.set_finalizers (scope :: P.finalizers ());
    P.emit_finalizer_block scope saved_finalizers;
    P.emitf "pia_raise(%s);" caught;
    (match P.exn_frames () with _ :: rest -> P.set_exn_frames rest | [] -> ());
    P.set_finalizers (match P.finalizers () with _ :: rest -> rest | [] -> []);
    P.emit "}";
    P.set_exn_frames saved_exn_frames;
    P.set_finalizers saved_finalizers;
    result
end

module type FINALIZERS_S = sig
  val emitf : ('a, unit, string, unit) format4 -> 'a
  val emit_block : Mir_types.mir_statement list -> unit
  val exn_frames : unit -> string list
  val finalizers : unit -> finalizer_scope list
  val set_finalizers : finalizer_scope list -> unit
end

module MakeFinalizers (P : FINALIZERS_S) = struct
  let rec emit_finalizer_block scope rest =
    let saved_finalizers = P.finalizers () in
    P.emitf "pia_exn_top = %s.prev;" scope.frame;
    P.set_finalizers rest;
    P.emit_block scope.statements;
    P.set_finalizers saved_finalizers

  and emit_return_restore () =
    match List.rev (P.exn_frames ()) with
    | outermost :: _ -> P.emitf "pia_exn_top = %s.prev;" outermost
    | [] -> ()

  and unwind_return scopes =
    match scopes with
    | [] -> ()
    | scope :: rest ->
        emit_finalizer_block scope rest;
        unwind_return rest

  and emit_return_cleanup () =
    match P.finalizers () with
    | [] -> emit_return_restore ()
    | scopes -> unwind_return scopes
end
