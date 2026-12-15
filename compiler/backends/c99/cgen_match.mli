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

module type GEN_MATCH_S = sig
  val gen_expression : Ast.expression -> string
  val temp : string -> string
  val emitf : ('a, unit, string, unit) format4 -> 'a
  val gen_match_cases : string -> string -> string -> Ast.case list -> unit
end

module MakeGenMatch : functor (P : GEN_MATCH_S) -> sig
  val gen_match : Ast.expression -> Ast.case list -> string
end
