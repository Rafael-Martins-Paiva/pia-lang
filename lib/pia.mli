module Ast = Ast
module Diagnostic = Diagnostic
module Driver = Driver
module Pia_format = Pia_format
module Phase = Phase
module Pipeline = Pipeline
module Reserved = Reserved
module Result_ext = Result_ext
module Source_file = Source_file
module Span = Span

val version : string

val check_source :
  source_name:string ->
  contents:string ->
  ?options:Driver.options ->
  unit ->
  (unit, Diagnostic.t list) result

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
