val json_string : string -> string
val json_list : ('a -> string) -> 'a list -> string
val json_object : (string * string) list -> string
val json_string_list : string list -> string
val sorted_strings : String.t list -> String.t list
val checked_type_name : Check_types.ty -> string
val trust_clause_json : Check_attributes.trust_clause -> string
val trust_clause_name : Check_attributes.trust_clause -> string

val inferred :
  'a ->
  ('a, Security_checks.requirements) Hashtbl.t ->
  Security_checks.requirements

val data_labels : Ast.attribute list -> string list
val exposed : Checker.checked_module -> string -> bool
val type_dependencies : Check_types.ty -> string list
val param_json : Check_registry.param_info -> string

val rendered_constraint :
  Check_registry.function_info -> string -> string -> string

val function_json :
  Checker.checked_module ->
  Checker.checked_function ->
  (string, Security_checks.requirements) Hashtbl.t ->
  string

val type_json : Checker.checked_module -> Check_patterns.type_info -> string

val trait_method_json :
  Checker.checked_module -> Check_registry.trait_method_info -> string

val trait_json :
  Checker.checked_module ->
  Check_registry.registry ->
  string ->
  Check_registry.trait_info ->
  string

val value_json : Checker.checked_module -> Checker.checked_value -> string

val generate :
  ?sign_seed:string ->
  registry:Check_registry.registry ->
  checked_modules:Checker.checked_module list ->
  Checker.checked_module ->
  string
