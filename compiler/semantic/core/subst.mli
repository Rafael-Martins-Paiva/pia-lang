val substitute_type :
  (string * Check_types.ty) list -> Check_types.ty -> Check_types.ty

val replacements : 'a list -> 'b list -> ('a * 'b) list

val instantiate :
  string list -> Check_types.ty list -> Check_types.ty -> Check_types.ty

val fresh_type_args : 'a list -> Check_types.ty list
