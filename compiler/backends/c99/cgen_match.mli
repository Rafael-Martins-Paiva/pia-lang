module type S = sig
  val emit : string -> unit
  val emitf : ('a, unit, string, unit) format4 -> 'a
  val emit_pattern : string -> Ast.pattern -> (unit -> unit) -> unit
  val emit_block_value : Ast.statement list -> string -> unit
  val gen_expression : Ast.expression -> string
end

module Make : functor (P : S) -> sig
  val gen_match_cases : string -> string -> string -> Ast.case list -> unit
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

module MakeMirGuard : functor (P : S_MIR) -> sig
  val gen_match_cases :
    string -> string -> string -> mir_guard_case list -> unit
end

module type GEN_MATCH_S = sig
  val gen_expression : Mir_types.mir_expression -> string
  val temp : string -> string
  val emitf : ('a, unit, string, unit) format4 -> 'a

  val gen_match_cases :
    string -> string -> string -> mir_guard_case list -> unit
end

module MakeGenMatch : functor (P : GEN_MATCH_S) -> sig
  val gen_match : Mir_types.mir_expression -> mir_guard_case list -> string
end
