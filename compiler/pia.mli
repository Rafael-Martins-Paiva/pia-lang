module Build_cache = Build_cache
module Diagnostic = Diagnostic
module Json = Json
module Driver = Driver
module Project = Project

module Ed25519 : sig
  val public_key_of_seed : string -> string
  val sign : string -> string -> string
  val verify : string -> string -> string -> bool
end
module Pia_format = Pia_format
module Source_file = Source_file
module Span = Span

val version : string

val check_source :
  source_name:string ->
  contents:string ->
  ?options:Driver.options ->
  unit ->
  (unit, Diagnostic.t list) result

val check_source_checked :
  source_name:string ->
  contents:string ->
  ?options:Driver.options ->
  unit ->
  (Checker.result, Diagnostic.t list) result

val contract_source :
  source_name:string ->
  contents:string ->
  ?options:Driver.options ->
  unit ->
  (string, Diagnostic.t list) result

val build_source :
  source_name:string ->
  contents:string ->
  ?options:Driver.options ->
  unit ->
  (string, Diagnostic.t list) result

val check_source_with_warnings :
  source_name:string ->
  contents:string ->
  ?options:Driver.options ->
  unit ->
  (Diagnostic.t list, Diagnostic.t list) result

val contract_source_with_warnings :
  source_name:string ->
  contents:string ->
  ?options:Driver.options ->
  unit ->
  ((string * Diagnostic.t list), Diagnostic.t list) result

val build_source_with_warnings :
  source_name:string ->
  contents:string ->
  ?options:Driver.options ->
  unit ->
  ((string * Diagnostic.t list), Diagnostic.t list) result
