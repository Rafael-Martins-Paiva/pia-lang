type checked_function = {
  checked_function_info : Check_registry.function_info;
  checked_function_body : Ast.statement list;
  checked_function_body_hir : Hir.statement list;
}

val has_return : Ast.statement list -> bool

val check_function :
  Check_registry.registry ->
  string ->
  Ast.function_decl ->
  Check_types.aliases ->
  checked_function
