val attr : Ast.ident -> Ast.attribute list -> Ast.attribute option
val payload : Ast.ident -> Ast.attribute list -> string list
val expose_spec : Ast.attribute list -> bool * string list
val check_duplicate_names : code:string -> kind:string -> string list -> unit

val register_module_shell :
  Check.registry -> string -> string -> Ast.module_ -> Check.module_info

val register_type_shells : Check.registry -> string -> Ast.module_ -> unit
val scheme_vars : string list -> Check.tyvar list
val scheme_env : 'a list -> Check.tyvar list -> ('a * Check.ty) list
val check_item_attributes : Ast.attribute list -> unit
val known_type_constraints : string list
val canonical_type_constraint : Check.registry -> string -> string -> string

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
