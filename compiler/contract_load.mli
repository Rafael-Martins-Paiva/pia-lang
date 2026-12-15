exception Load_error of string

val load : contents:string -> string * Ast.module_
val load_file : string -> string * string * Ast.module_
