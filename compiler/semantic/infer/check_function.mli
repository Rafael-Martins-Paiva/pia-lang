type checked_function = {
  checked_function_info : Check.function_info;
  checked_function_body : Ast.statement list;
}

val has_return : Ast.statement list -> bool

val check_function :
  Check.registry ->
  string ->
  Ast.function_decl ->
  Check.aliases ->
  checked_function
