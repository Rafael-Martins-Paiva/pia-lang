val find_in : ('a, 'b) Hashtbl.t -> 'a -> 'b option
val pattern_bound_names : Ast.pattern -> Ast.ident list -> Ast.ident list
val drop_checked : int -> 'a list -> 'a list

val checked_kind_dictionary_keys :
  Check_registry.registry ->
  Checker.checked_module list ->
  (string * string) list
