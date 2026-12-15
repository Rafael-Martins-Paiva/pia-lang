val json_string : string -> string
val json_list : ('a -> string) -> 'a list -> string
val json_object : (string * string) list -> string
val json_string_list : string list -> string
val sorted_strings : String.t list -> String.t list
val checked_type_name : Check_types.ty -> string
val trust_clause_json : Check.trust_clause -> string
val trust_clause_name : Check_attributes.trust_clause -> string

val inferred :
  'a ->
  ('a, Security_checks.requirements) Hashtbl.t ->
  Security_checks.requirements

val data_labels : Ast.attribute list -> string list
val exposed : Check_driver.checked_module -> string -> bool
val type_dependencies : Check_types.ty -> string list
val param_json : Check.param_info -> string
val rendered_constraint : Check.function_info -> string -> string -> string

val function_json :
  Check_driver.checked_module ->
  Check_driver.checked_function ->
  (string, Security_checks.requirements) Hashtbl.t ->
  string

val type_json : Check_driver.checked_module -> Check.type_info -> string

val trait_method_json :
  Check_driver.checked_module -> Check.trait_method_info -> string

val trait_json :
  Check_driver.checked_module ->
  Check.registry ->
  string ->
  Check.trait_info ->
  string

val value_json :
  Check_driver.checked_module -> Check_driver.checked_value -> string

val generate :
  registry:Check.registry ->
  checked_modules:Check_driver.checked_module list ->
  Check_driver.checked_module ->
  string
