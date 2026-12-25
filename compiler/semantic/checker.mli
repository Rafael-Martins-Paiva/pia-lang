type checked_function = Check_function.checked_function = {
  checked_function_info : Check_registry.function_info;
  checked_function_body : Ast.statement list;
  checked_function_body_hir : Hir.statement list;
}

type checked_value = Check_values.checked_value = {
  checked_value_info : Check_registry.value_info;
  checked_value_expression : Ast.expression;
  checked_value_hir : Hir.expression;
}

type checked_module = {
  checked_module_name : string;
  checked_module_path : string;
  checked_module_source : string;
  checked_module_attributes : Ast.attribute list;
  checked_functions : checked_function list;
  checked_values : checked_value list;
  checked_exposed_names : string list;
  checked_exposed_all : bool;
  checked_module_caps : string list option;
  checked_module_effects : string list option;
  checked_module_privileges : Check_attributes.privilege list option;
  checked_module_trust : Check_attributes.trust_clause list;
  checked_module_policy : string list;
  checked_module_confirmations : string list;
}

type result = {
  registry : Check_registry.registry;
  modules : checked_module list;
  warnings : Diagnostic.t list;
}

val attr : Ast.ident -> Ast.attribute list -> Ast.attribute option
val payload : Ast.ident -> Ast.attribute list -> string list
val expose_spec : Ast.attribute list -> bool * string list

val type_of :
  Check_registry.registry ->
  string ->
  Check_types.aliases ->
  Ast.type_expr ->
  Check_types.ty

val check_known :
  Check_registry.registry ->
  string ->
  Check_types.aliases ->
  Ast.type_expr ->
  unit

val register_module_shell :
  Check_registry.registry ->
  string ->
  string ->
  Ast.module_ ->
  Check_registry.module_info

val check_duplicate_names : code:string -> kind:string -> string list -> unit

val register_type_shells :
  Check_registry.registry -> string -> Ast.module_ -> unit

val scheme_vars : string list -> Check_types.tyvar list
val scheme_env : 'a list -> Check_types.tyvar list -> ('a * Check_types.ty) list

val check_known_with_params :
  Check_registry.registry ->
  string ->
  Check_types.aliases ->
  Ast.ident list ->
  Ast.type_expr ->
  unit

val type_of_with_params :
  Check_registry.registry ->
  string ->
  Check_types.aliases ->
  (Ast.ident * Check_types.ty) list ->
  Ast.type_expr ->
  Check_types.ty

val complete_type_defs :
  Check_registry.registry ->
  string ->
  Ast.module_ ->
  Check_types.aliases ->
  unit

val check_item_attributes : Ast.attribute list -> unit
val known_type_constraints : string list

val canonical_type_constraint :
  Check_registry.registry -> string -> Check_types.aliases -> string -> string

val validate_type_param_constraints :
  Check_registry.registry ->
  (string * Ast.module_ * Check_types.aliases) list ->
  unit

val register_traits :
  Check_registry.registry ->
  (string * 'a * 'b * Ast.module_) list ->
  Check_types.aliases ->
  unit

val resolve_supertraits :
  Check_registry.registry ->
  (string * 'a * 'b * Ast.module_) list ->
  Check_types.aliases ->
  unit

val validate_supertrait_impls : Check_registry.registry -> unit

val checked_impl_type :
  string ->
  Check_types.aliases ->
  Check_registry.registry ->
  Ast.type_expr ->
  Check_types.ty

val checked_associated_type :
  string ->
  Check_types.aliases ->
  Check_registry.registry ->
  Ast.ident list ->
  Ast.type_expr ->
  Check_types.ty

val impl_runtime_tag : Check_registry.registry -> Check_types.ty -> string
val impl_runtime_name : Check_types.ty -> string
val safe_component : string -> string

val find_trait_method :
  Check_registry.trait_info -> string -> Check_registry.trait_method_info option

val checked_type_to_ast : Check_types.ty -> Ast.type_expr

val expand_async_defs :
  (string * 'a * 'b * Ast.module_) list -> (string * 'a * 'b * Ast.module_) list

val expand_trait_impls :
  Check_registry.registry ->
  ?strict:bool ->
  (string * 'a * 'b * Ast.module_) list ->
  (string * 'a * 'b * Ast.module_) list
(** [strict] rejects orphan impls (ADR 0006): the implementing module
    must define the trait or the target type. *)

val projection_type_params :
  Check_registry.registry ->
  string ->
  Check_types.aliases ->
  Ast.function_decl ->
  string list

val register_functions :
  Check_registry.registry ->
  string ->
  Ast.module_ ->
  Check_types.aliases ->
  Ast.ident list ->
  bool ->
  unit

val register_values :
  Check_registry.registry ->
  string ->
  Ast.module_ ->
  Check_types.aliases ->
  unit

val register_reexports :
  Check_registry.registry -> string -> Ast.module_ -> unit

val check_value :
  Check_registry.registry ->
  string ->
  Ast.value_decl ->
  Check_types.aliases ->
  Check_values.checked_value option

val check_values :
  Check_registry.registry ->
  string ->
  Ast.module_ ->
  Check_types.aliases ->
  Check_values.checked_value list

val dummy_function : string -> Check_types.ty -> Check_registry.function_info
val has_return : Ast.statement list -> bool

val check_function :
  Check_registry.registry ->
  string ->
  Ast.function_decl ->
  Check_types.aliases ->
  Check_function.checked_function

val verify_exposed :
  Check_registry.registry ->
  string ->
  Span.t option ->
  Ast.module_ ->
  bool ->
  Ast.ident list ->
  unit

val check_exposed_signature :
  Check_registry.registry ->
  string ->
  string list ->
  bool ->
  Check_types.ty ->
  unit

val verify_exposed_signature :
  Check_registry.registry ->
  string ->
  string list ->
  bool ->
  Check_types.ty ->
  unit

val verify_exposed_types :
  Check_registry.registry -> string -> string list -> bool -> unit

val verify_release :
  'a ->
  release:bool ->
  no_expose_all:bool ->
  unseal:'b list ->
  module_name:'c ->
  Ast.attribute list ->
  bool ->
  unit

val register_import :
  Check_registry.registry ->
  'a ->
  unseal:Ast.ident list ->
  release:'b ->
  Ast.import_decl ->
  Check_types.aliases ->
  unit

type expanded_module = string * string * string * Ast.module_

val expand_nested_modules :
  expanded_module list -> (string * string * string * Ast.module_) list

val check_modules :
  registry:Check_registry.registry ->
  modules:expanded_module list ->
  unseal:Ast.ident list ->
  release:bool ->
  no_expose_all:bool ->
  result
