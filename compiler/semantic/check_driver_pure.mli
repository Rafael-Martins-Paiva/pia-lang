val collect_defined_names : Ast.module_ -> Ast.ident list
val render_type : Ast.type_expr -> Ast.ident
val checked_type_name : Check_types.ty -> string
val checked_type_to_ast : Check_types.ty -> Ast.type_expr
