type checked_function = Check_function.checked_function = {
  checked_function_info : Check.function_info;
  checked_function_body : Ast.statement list;
}

type checked_value = Check_values.checked_value = {
  checked_value_info : Check.value_info;
  checked_value_expression : Ast.expression;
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
  checked_module_trust : Check.trust_clause list;
  checked_module_policy : string list;
  checked_module_confirmations : string list;
}

type result = { registry : Check.registry; modules : checked_module list }

val attr : Ast.ident -> Ast.attribute list -> Ast.attribute option
val payload : Ast.ident -> Ast.attribute list -> string list
val expose_spec : Ast.attribute list -> bool * string list
val collect_defined_names : Ast.module_ -> Ast.ident list
val render_type : Ast.type_expr -> Ast.ident
val checked_type_name : Check_types.ty -> string

val type_of :
  Check.registry -> string -> Check.aliases -> Ast.type_expr -> Check.ty

val check_known :
  Check.registry -> string -> Check.aliases -> Ast.type_expr -> unit

val register_module_shell :
  Check.registry -> string -> string -> Ast.module_ -> Check.module_info

val check_duplicate_names : code:string -> kind:string -> string list -> unit
val register_type_shells : Check.registry -> string -> Ast.module_ -> unit
val scheme_vars : string list -> Check.tyvar list
val scheme_env : 'a list -> Check.tyvar list -> ('a * Check.ty) list

val check_known_with_params :
  Check.registry ->
  string ->
  Check.aliases ->
  Ast.ident list ->
  Ast.type_expr ->
  unit

val type_of_with_params :
  Check.registry ->
  string ->
  Check.aliases ->
  (Ast.ident * Check.ty) list ->
  Ast.type_expr ->
  Check.ty

val complete_type_defs :
  Check.registry -> string -> Ast.module_ -> Check.aliases -> unit

val check_item_attributes : Ast.attribute list -> unit
val known_type_constraints : string list
val canonical_type_constraint : Check.registry -> string -> string -> string

val register_traits :
  Check.registry ->
  (string * 'a * 'b * Ast.module_) list ->
  Check.aliases ->
  unit

val checked_impl_type :
  string -> Check.aliases -> Check.registry -> Ast.type_expr -> Check.ty

val checked_associated_type :
  string ->
  Check.aliases ->
  Check.registry ->
  Ast.ident list ->
  Ast.type_expr ->
  Check.ty

val impl_runtime_tag : Check.registry -> Check_types.ty -> string
val impl_runtime_name : Check_types.ty -> string
val safe_component : string -> string

val find_trait_method :
  Check.trait_info -> string -> Check.trait_method_info option

val checked_type_to_ast : Check_types.ty -> Ast.type_expr

val expand_trait_impls :
  Check.registry ->
  (string * 'a * 'b * Ast.module_) list ->
  (string * 'a * 'b * Ast.module_) list

val projection_type_params :
  Check.registry -> string -> Ast.function_decl -> string list

val register_functions :
  Check.registry ->
  string ->
  Ast.module_ ->
  Check.aliases ->
  Ast.ident list ->
  bool ->
  unit

val register_values :
  Check.registry -> string -> Ast.module_ -> Check.aliases -> unit

val check_value :
  Check.registry ->
  string ->
  Ast.value_decl ->
  Check.aliases ->
  Check_values.checked_value option

val check_values :
  Check.registry ->
  string ->
  Ast.module_ ->
  Check.aliases ->
  Check_values.checked_value list

val dummy_function : string -> Check.ty -> Check.function_info
val has_return : Ast.statement list -> bool

val check_function :
  Check.registry ->
  string ->
  Ast.function_decl ->
  Check.aliases ->
  Check_function.checked_function

val verify_exposed :
  Check.registry ->
  string ->
  Span.t option ->
  Ast.module_ ->
  bool ->
  Ast.ident list ->
  unit

val check_exposed_signature :
  Check.registry -> string -> string list -> bool -> Check_types.ty -> unit

val verify_exposed_signature :
  Check.registry -> string -> string list -> bool -> Check_types.ty -> unit

val verify_exposed_types :
  Check.registry -> string -> string list -> bool -> unit

val verify_release :
  'a ->
  release:bool ->
  no_expose_all:bool ->
  unseal:'b list ->
  legacy_visibility:bool ->
  module_name:'c ->
  Ast.attribute list ->
  bool ->
  unit

val register_import :
  Check.registry ->
  'a ->
  unseal:Ast.ident list ->
  release:'b ->
  legacy_visibility:bool ->
  Ast.import_decl ->
  Check.aliases ->
  unit

val expand_nested_modules :
  Check_modules.expanded_module list ->
  (string * string * string * Ast.module_) list

val check_modules :
  registry:Check.registry ->
  modules:Check_modules.expanded_module list ->
  unseal:Ast.ident list ->
  release:bool ->
  no_expose_all:bool ->
  legacy_visibility:bool ->
  result
