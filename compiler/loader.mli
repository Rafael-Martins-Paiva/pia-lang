type options = Check_session.options

type source_module = {
  module_name : string;
  module_path : string;
  module_source : string;
  syntax : Ast.module_;
}

type 'a stage_result = ('a, Diagnostic.t list) result

val read_file : string -> (string, string) result
val module_name_from_path : string -> string
val canonical_path : string -> string

val lex_parse_stage : string -> string -> Ast.module_ stage_result
val read_parse_stage : string -> source_module stage_result
val contract_stage :
  Contract_trust.config -> string -> source_module stage_result
val imported_module_names : Ast.module_ -> Ast.ident list
val stdlib_roots : string list
val find_stdlib_module : string -> string option
val nested_module_components : Ast.ident list -> Ast.item list -> bool
val find_dependency : Project.project option -> string -> string -> string option

val collect_stage :
  Project.project option ->
  Contract_trust.config ->
  string ->
  Ast.module_ ->
  source_module list ref ->
  string list ref ->
  string list ref ->
  Diagnostic.t list ref ->
  unit stage_result

val aliases_for : Ast.module_ -> Check_types.aliases

val check_source_stage :
  source_name:string ->
  contents:string ->
  options:options ->
  Checker.result stage_result

val check_modules :
  source_module list -> options:options -> Checker.result

val check_modules_stage :
  source_module list -> options:options -> Checker.result stage_result

val check_source :
  source_name:string ->
  contents:string ->
  options:options ->
  Checker.result

val check_source_entries : string -> string -> options -> Checker.result
