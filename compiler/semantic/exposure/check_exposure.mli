val verify_exposed :
  Check_registry.registry ->
  string ->
  Span.t option ->
  Ast.module_ ->
  bool ->
  Ast.ident list ->
  unit

val check_exposed_signature :
  Check_registry.registry -> string -> string list -> bool -> Check_types.ty -> unit

val verify_exposed_types :
  Check_registry.registry -> string -> string list -> bool -> unit

val verify_release :
  'a ->
  release:bool ->
  no_expose_all:bool ->
  unseal:'b list ->
  legacy_visibility:bool ->
  module_name:'c ->
  Ast.attribute list ->
  bool ->
  unit

val verify_exposed_signature :
  Check_registry.registry -> string -> string list -> bool -> Check_types.ty -> unit
