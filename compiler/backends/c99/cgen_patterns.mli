module type S = sig
  type emitter

  val temp : emitter -> string -> string
  val emit : emitter -> string -> unit
  val literal_string : emitter -> string -> string
end

module Make : functor (P : S) -> sig
  val temp : P.emitter -> string -> string
  val emit : P.emitter -> string -> unit
  val emitf : P.emitter -> ('a, unit, string, unit) format4 -> 'a
  val local_name : string -> string
  val c_string : string -> string
  val c_bytes : string -> string
  val clean_number : string -> string
  val constructor_short : string -> string
  val find_in : ('a, 'b) Hashtbl.t -> 'a -> 'b option

  val emit_pattern :
    P.emitter ->
    Check_registry.registry ->
    string ->
    Ast.pattern ->
    (unit -> unit) ->
    unit
end
