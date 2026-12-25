val attr : Ast.ident -> Ast.attribute list -> Ast.attribute option
val payload : Ast.ident -> Ast.attribute list -> string list
val expose_spec : Ast.attribute list -> bool * string list
val check_duplicate_names : code:string -> kind:string -> string list -> unit

val register_module_shell :
  Check_registry.registry ->
  string ->
  string ->
  Ast.module_ ->
  Check_registry.module_info

val register_type_shells :
  Check_registry.registry -> string -> Ast.module_ -> unit

val scheme_vars : string list -> Check_types.tyvar list
val scheme_env : 'a list -> Check_types.tyvar list -> ('a * Check_types.ty) list
val check_item_attributes : Ast.attribute list -> unit
val known_type_constraints : string list

val canonical_type_constraint :
  Check_registry.registry -> string -> Check_types.aliases -> string -> string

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

val register_import :
  Check_registry.registry ->
  'a ->
  unseal:Ast.ident list ->
  release:'b ->
  Ast.import_decl ->
  Check_types.aliases ->
  unit

val register_reexports :
  Check_registry.registry -> string -> Ast.module_ -> unit
