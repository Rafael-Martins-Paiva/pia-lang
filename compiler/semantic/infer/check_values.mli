type checked_value = {
  checked_value_info : Check_registry.value_info;
  checked_value_expression : Ast.expression;
  checked_value_hir : Hir.expression;
}

val dummy_function : string -> Check_types.ty -> Check_registry.function_info

val register_values :
  Check_registry.registry ->
  string ->
  Ast.module_ ->
  Check_types.aliases ->
  unit

val check_value :
  Check_registry.registry ->
  string ->
  Ast.value_decl ->
  Check_types.aliases ->
  checked_value option

val check_values :
  Check_registry.registry ->
  string ->
  Ast.module_ ->
  Check_types.aliases ->
  checked_value list
