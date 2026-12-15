type options = {
  release : bool;
  unseal : string list;
  legacy_visibility : bool;
  no_expose_all : bool;
}

type source_module = {
  module_name : string;
  module_path : string;
  module_source : string;
  syntax : Ast.module_;
}

val read_file : string -> (string, string) result
val module_name_from_path : string -> string
val canonical_path : string -> string
val parse_file : string -> source_module
val imported_module_names : Ast.module_ -> Ast.ident list
val stdlib_roots : string list
val find_stdlib_module : string -> string option
val nested_module_components : Ast.ident list -> Ast.item list -> bool
val find_dependency : string -> string -> string option

val collect_dependencies :
  string ->
  Ast.module_ ->
  source_module list ref ->
  string list ref ->
  string list ref ->
  unit

val aliases_for : Ast.module_ -> Check.aliases

val check_source :
  source_name:string ->
  contents:string ->
  options:options ->
  Check_driver.result

val check_modules : source_module list -> options:options -> Check_driver.result
val check_source_entries : string -> string -> options -> Check_driver.result
