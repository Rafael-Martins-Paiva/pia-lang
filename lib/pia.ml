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

let version = "0.1.0"

let check_source ~source_name ~contents ?(options = Driver.default_options) () =
  let source = Source_file.make ~name:source_name ~contents in
  Driver.check source ~options

let contract_source ~source_name ~contents ?(options = Driver.default_options) () =
  let source = Source_file.make ~name:source_name ~contents in
  Driver.contract source ~options

let build_source ~source_name ~contents ?(options = Driver.default_options) () =
  let source = Source_file.make ~name:source_name ~contents in
  Driver.build source ~options
