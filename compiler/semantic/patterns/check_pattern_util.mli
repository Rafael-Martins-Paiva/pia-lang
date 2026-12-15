val expand_or_pattern : Ast.pattern -> Ast.pattern list
val cartesian : Ast.pattern list list -> Ast.pattern list list
val list_to_or : Ast.pattern list -> Ast.pattern
val check_pattern_arity : string -> int -> int -> unit
val list_pattern_to_cons : Ast.pattern list -> Ast.pattern
val pattern_roots : Ast.pattern -> Ast.pattern list
val constructor_short : string -> string
