module Build_cache = Build_cache
module Diagnostic = Diagnostic
module Json = Json
module Driver = Driver
module Project = Project
module Ed25519 = Ed25519
module Pia_format = Pia_format
module Source_file = Source_file
module Span = Span

let version = Driver.version

let check_source ~source_name ~contents ?(options = Driver.default_options) () =
  let source = Source_file.make ~name:source_name ~contents in
  Driver.check source ~options

(* Full checked result (registry + modules) for tooling such as the
   language server, which resolves cross-module signatures from the
   checker registry instead of re-scanning source text. *)
let check_source_checked ~source_name ~contents
    ?(options = Driver.default_options) () =
  let source = Source_file.make ~name:source_name ~contents in
  Driver.check_stage source ~options

let contract_source ~source_name ~contents ?(options = Driver.default_options)
    () =
  let source = Source_file.make ~name:source_name ~contents in
  Driver.contract source ~options

let build_source ~source_name ~contents ?(options = Driver.default_options) () =
  let source = Source_file.make ~name:source_name ~contents in
  Driver.build source ~options

let check_source_with_warnings ~source_name ~contents
    ?(options = Driver.default_options) () =
  let source = Source_file.make ~name:source_name ~contents in
  Driver.check_with_warnings source ~options

let contract_source_with_warnings ~source_name ~contents
    ?(options = Driver.default_options) () =
  let source = Source_file.make ~name:source_name ~contents in
  Driver.contract_with_warnings source ~options

let build_source_with_warnings ~source_name ~contents
    ?(options = Driver.default_options) () =
  let source = Source_file.make ~name:source_name ~contents in
  Driver.build_with_warnings source ~options
