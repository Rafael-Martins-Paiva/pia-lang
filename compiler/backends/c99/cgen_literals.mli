module type S = sig
  type emitter

  val temp : emitter -> string -> string
  val emit : emitter -> string -> unit
end

module Make : functor (P : S) -> sig
  val temp : P.emitter -> string -> string
  val emitf : P.emitter -> ('a, unit, string, unit) format4 -> 'a
  val literal_string : P.emitter -> string -> string
  val gen_literal : P.emitter -> Ast.literal -> string
end
