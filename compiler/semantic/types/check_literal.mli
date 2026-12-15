val int_of_literal : string -> int64
val render_integer_literal : string -> string
val float_of_literal : string -> float
val check : Ast.literal -> Check_types.ty * Ast.expression
