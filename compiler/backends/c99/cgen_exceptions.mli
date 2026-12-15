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

module Make : functor (P : S) -> sig
  val gen_try_finally :
    Ast.statement list ->
    Ast.case list ->
    Mir_types.mir_statement list ->
    string
end

module type FINALIZERS_S = sig
  val emitf : ('a, unit, string, unit) format4 -> 'a
  val emit_block : Mir_types.mir_statement list -> unit
  val exn_frames : unit -> string list
  val finalizers : unit -> finalizer_scope list
  val set_finalizers : finalizer_scope list -> unit
end

module MakeFinalizers : functor (P : FINALIZERS_S) -> sig
  val emit_finalizer_block : finalizer_scope -> finalizer_scope list -> unit
  val emit_return_restore : unit -> unit
  val unwind_return : finalizer_scope list -> unit
  val emit_return_cleanup : unit -> unit
end
