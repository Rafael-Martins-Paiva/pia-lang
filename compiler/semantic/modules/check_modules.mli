type expanded_module = string * string * string * Ast.module_

val expand_nested_modules :
  expanded_module list -> (string * string * string * Ast.module_) list
