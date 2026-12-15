type checked_value = {
  checked_value_info : Check.value_info;
  checked_value_expression : Ast.expression;
}

val dummy_function : string -> Check.ty -> Check.function_info

val register_values :
  Check.registry -> string -> Ast.module_ -> Check.aliases -> unit

val check_value :
  Check.registry ->
  string ->
  Ast.value_decl ->
  Check.aliases ->
  checked_value option

val check_values :
  Check.registry -> string -> Ast.module_ -> Check.aliases -> checked_value list
