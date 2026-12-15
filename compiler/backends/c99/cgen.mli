type finalizer_scope = Cgen_exceptions.finalizer_scope = {
  frame : string;
  statements : Ast.statement list;
}

type emitter = {
  mutable output : Buffer.t;
  auxiliary : Buffer.t;
  mutable temp_counter : int;
  mutable exn_frames : string list;
  mutable finalizers : finalizer_scope list;
  mutable current_dictionary_params : string list;
  mono_clones : (string, string) Hashtbl.t;
  mono_value_clones : (string, unit) Hashtbl.t;
  mutable inline_functions : (string * Mir.inline_candidate) list;
}

val create_emitter : unit -> emitter
val emit : emitter -> string -> unit
val emitf : emitter -> ('a, unit, string, unit) format4 -> 'a
val emit_aux : emitter -> string -> unit
val emitf_aux : emitter -> ('a, unit, string, unit) format4 -> 'a
val temp : emitter -> string -> string
val mangle : string -> string
val func_name : string -> string
val function_pointer_name : string -> string
val value_name : string -> string
val constructor_name : string -> string
val local_name : string -> string
val local_value : string -> string
val constructor_short : string -> string
val constructor_key : string -> string -> string
val c_string : string -> string
val c_bytes : string -> string
val clean_number : string -> string
val find_in : ('a, 'b) Hashtbl.t -> 'a -> 'b option

module Literals : sig
  val temp : emitter -> string -> string
  val emitf : emitter -> ('a, unit, string, unit) format4 -> 'a
  val literal_string : emitter -> string -> string
  val gen_literal : emitter -> Ast.literal -> string
end

module Patterns : sig
  val temp : emitter -> string -> string
  val emit : emitter -> string -> unit
  val emitf : emitter -> ('a, unit, string, unit) format4 -> 'a
  val local_name : string -> string
  val c_string : string -> string
  val c_bytes : string -> string
  val clean_number : string -> string
  val constructor_short : string -> string
  val find_in : ('a, 'b) Hashtbl.t -> 'a -> 'b option

  val emit_pattern :
    emitter -> Check.registry -> string -> Ast.pattern -> (unit -> unit) -> unit
end

val gen_expression :
  emitter -> Check.registry -> string -> Hir.expression -> string

val gen_binary :
  emitter ->
  Check.registry ->
  string ->
  Ast.binary_op ->
  Ast.expression ->
  Ast.expression ->
  string

val gen_closure :
  emitter -> Check.registry -> string -> Hir.closure_decl -> string

val gen_indirect_call :
  emitter ->
  Check.registry ->
  string ->
  Ast.expression ->
  Ast.argument list ->
  string

val gen_call :
  emitter ->
  Check.registry ->
  string ->
  Ast.expression ->
  Ast.argument list ->
  string

val gen_named_call :
  emitter ->
  Check.registry ->
  string ->
  Ast.ident ->
  Ast.argument list ->
  string

val gen_match :
  emitter ->
  Check.registry ->
  string ->
  Hir.expression ->
  Hir.case list ->
  string

val gen_match_cases :
  emitter ->
  Check.registry ->
  string ->
  string ->
  string ->
  string ->
  Ast.case list ->
  unit

val gen_try_finally :
  emitter ->
  Check.registry ->
  string ->
  Ast.statement list ->
  Ast.case list ->
  Ast.statement list ->
  string

val emit_finalizer_block :
  emitter ->
  Check.registry ->
  string ->
  Pia__Cgen_exceptions.finalizer_scope ->
  Pia__Cgen_exceptions.finalizer_scope list ->
  unit

val emit_return_restore : emitter -> unit

val unwind_return :
  emitter ->
  Check.registry ->
  string ->
  Pia__Cgen_exceptions.finalizer_scope list ->
  unit

val emit_return_cleanup : emitter -> Check.registry -> string -> unit

val emit_pattern :
  emitter -> Check.registry -> string -> Ast.pattern -> (unit -> unit) -> unit

val literal_string : emitter -> string -> string
val gen_literal : emitter -> Ast.literal -> string
val c_params : int -> string
val c_args : int -> string
val constructor_arity : Check.registry -> Check.constructor_info -> int
val emit_constructor_definitions : emitter -> Check.registry -> unit
val emit_function_prototypes : emitter -> Check.registry -> unit
val checked_kind_dispatch_name : string -> string -> string
val checked_kind_concrete_dispatch_name : string -> string -> string
val emit_concrete_dispatch : emitter -> string -> int -> string -> unit

val emit_checked_dispatch :
  emitter -> string -> int -> string -> string list -> unit

val pattern_bound_names : Ast.pattern -> Ast.ident list -> Ast.ident list
val drop_checked : int -> 'a list -> 'a list

val checked_kind_dictionary_keys :
  Check.registry -> Check_driver.checked_module list -> (string * string) list

val checked_kind_keys_for : ('a * 'b) list -> 'a -> 'b list
val emit_checked_kind_dispatch : emitter -> (string * string) list -> unit
val emit_trait_dispatch : emitter -> Check.registry -> unit
val emit_function_ptr_wrappers : emitter -> Check.registry -> unit

val emit_function :
  emitter -> Check.registry -> string -> Check_driver.checked_function -> unit

val emit_module_values : emitter -> Check_driver.checked_module -> unit

val emit_module_value_prototypes :
  emitter -> Check_driver.checked_module -> unit

val emit_module_init :
  emitter -> Check.registry -> string -> Check_driver.checked_module -> unit

val find_main :
  Check_driver.checked_module list -> Check_driver.checked_function option

val emit_c_main : emitter -> Check_driver.checked_module list -> unit
val generate : Check_driver.result -> string
val write_file : string -> string -> unit
val read_file : string -> string option
val shell_quote : string -> string
val build : Check_driver.result -> output_path:string -> string
