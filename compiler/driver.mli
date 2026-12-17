type options = Check_session.options

val default_options : options
val version : string

val check_stage :
  Source_file.t -> options:options -> (Checker.result, Diagnostic.t list) result

val check : Source_file.t -> options:options -> (unit, Diagnostic.t list) result

val contract :
  Source_file.t -> options:options -> (string, Diagnostic.t list) result

val build :
  Source_file.t -> options:options -> (string, Diagnostic.t list) result

val check_with_warnings :
  Source_file.t ->
  options:options ->
  (Diagnostic.t list, Diagnostic.t list) result

val contract_with_warnings :
  Source_file.t ->
  options:options ->
  ((string * Diagnostic.t list), Diagnostic.t list) result

val build_with_warnings :
  Source_file.t ->
  options:options ->
  ((string * Diagnostic.t list), Diagnostic.t list) result
