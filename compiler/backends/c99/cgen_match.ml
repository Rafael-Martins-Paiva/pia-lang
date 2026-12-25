module type S = sig
  val emit : string -> unit
  val emitf : ('a, unit, string, unit) format4 -> 'a
  val emit_pattern : string -> Ast.pattern -> (unit -> unit) -> unit
  val emit_block_value : Ast.statement list -> string -> unit
  val gen_expression : Ast.expression -> string
end

module Make (P : S) = struct
  let rec gen_match_cases scrut result done_name (cases : Ast.case list) =
    let emit_case (case : Ast.case) =
      P.emitf "if (!%s) {" done_name;
      (match case.pattern with
      | Ast.OrPattern _ ->
          let rec alternatives pattern =
            match pattern with
            | Ast.OrPattern (left, right) ->
                alternatives left @ alternatives right
            | other -> [ other ]
          in
          let synthetic_cases =
            List.map
              (fun pattern -> { case with Ast.pattern })
              (alternatives case.pattern)
          in
          gen_match_cases scrut result done_name synthetic_cases
      | _ ->
          P.emit_pattern scrut case.pattern (fun () ->
              let emit_body () =
                P.emit_block_value case.body result;
                P.emitf "%s = 1;" done_name
              in
              match case.guard with
              | None -> emit_body ()
              | Some guard ->
                  let guard_name = P.gen_expression guard in
                  P.emitf "if (pia_truth(%s)) {" guard_name;
                  emit_body ();
                  P.emit "}"));
      P.emit "}"
    in
    List.iter emit_case cases
end

type mir_guard_case = {
  pattern : Ast.pattern;
  guard : Mir_types.mir_expression option;
  body : Mir_types.mir_statement list;
  span : Span.t option;
}

module type S_MIR = sig
  val emit : string -> unit
  val emitf : ('a, unit, string, unit) format4 -> 'a
  val emit_pattern : string -> Ast.pattern -> (unit -> unit) -> unit
  val emit_block_value : Mir_types.mir_statement list -> string -> unit
  val gen_expression_mir : Mir_types.mir_expression -> string
end

module MakeMirGuard (P : S_MIR) = struct
  let rec gen_match_cases scrut result done_name (cases : mir_guard_case list) =
    let emit_case (case : mir_guard_case) =
      P.emitf "if (!%s) {" done_name;
      (match case.pattern with
      | Ast.OrPattern _ ->
          let rec alternatives pattern =
            match pattern with
            | Ast.OrPattern (left, right) ->
                alternatives left @ alternatives right
            | other -> [ other ]
          in
          let synthetic_cases =
            List.map
              (fun pattern -> { case with pattern })
              (alternatives case.pattern)
          in
          gen_match_cases scrut result done_name synthetic_cases
      | _ ->
          P.emit_pattern scrut case.pattern (fun () ->
              let emit_body () =
                P.emit_block_value case.body result;
                P.emitf "%s = 1;" done_name
              in
              match case.guard with
              | None -> emit_body ()
              | Some guard ->
                  let guard_name = P.gen_expression_mir guard in
                  P.emitf "if (pia_truth(%s)) {" guard_name;
                  emit_body ();
                  P.emit "}"));
      P.emit "}"
    in
    List.iter emit_case cases
end

module type GEN_MATCH_S = sig
  val gen_expression : Mir_types.mir_expression -> string
  val temp : string -> string
  val emitf : ('a, unit, string, unit) format4 -> 'a

  val gen_match_cases :
    string -> string -> string -> mir_guard_case list -> unit
end

module MakeGenMatch (P : GEN_MATCH_S) = struct
  let gen_match scrutinee cases =
    let scrut = P.gen_expression scrutinee in
    let result = P.temp "match" in
    let done_name = P.temp "done" in
    P.emitf "PValue %s = pia_unit();" result;
    P.emitf "int %s = 0;" done_name;
    P.gen_match_cases scrut result done_name cases;
    P.emitf "if (!%s) pia_fail(\"non-exhaustive match\");" done_name;
    result
end
