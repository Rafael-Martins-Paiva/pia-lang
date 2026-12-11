type options = {
  release : bool;
  unseal : string list;
  legacy_visibility : bool;
  no_expose_all : bool;
}

val default_options : options
val pipeline : Phase.t list

val check :
  Source_file.t ->
  options:options ->
  (unit, Diagnostic.t list) result

val contract :
  Source_file.t ->
  options:options ->
  (string, Diagnostic.t list) result

val build :
  Source_file.t ->
  options:options ->
  (string, Diagnostic.t list) result
