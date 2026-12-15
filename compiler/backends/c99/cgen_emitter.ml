type finalizer_scope = Cgen_exceptions.finalizer_scope = {
  frame : string;
  statements : Mir_types.mir_statement list;
}

type emitter = {
  mutable output : Buffer.t;
  auxiliary : Buffer.t;
  mutable temp_counter : int;
  mutable exn_frames : string list;
  mutable finalizers : finalizer_scope list;
  mutable current_dictionary_params : string list;
  mono_clones : (string, string) Hashtbl.t;
  mono_value_clones : (string, unit) Hashtbl.t;
  mutable inline_functions : (string * Mir_inline_named.inline_candidate) list;
}

let create_emitter () =
  {
    output = Buffer.create 8192;
    auxiliary = Buffer.create 8192;
    temp_counter = 0;
    exn_frames = [];
    finalizers = [];
    current_dictionary_params = [];
    mono_clones = Hashtbl.create 16;
    mono_value_clones = Hashtbl.create 16;
    inline_functions = [];
  }

let emit emitter text =
  Buffer.add_string emitter.output text;
  Buffer.add_char emitter.output '\n'

let emitf emitter format = Printf.ksprintf (emit emitter) format

let emit_aux emitter text =
  Buffer.add_string emitter.auxiliary text;
  Buffer.add_char emitter.auxiliary '\n'

let emitf_aux emitter format = Printf.ksprintf (emit_aux emitter) format

let temp emitter prefix =
  let number = emitter.temp_counter in
  emitter.temp_counter <- emitter.temp_counter + 1;
  Printf.sprintf "pia_t%d_%s" number prefix

let mangle = Cgen_names.mangle
let func_name = Cgen_names.func_name
let function_pointer_name = Cgen_names.function_pointer_name
let value_name = Cgen_names.value_name
let constructor_name = Cgen_names.constructor_name
let local_name = Cgen_names.local_name
let local_value = Cgen_names.local_value
let constructor_short = Cgen_names.constructor_short
let constructor_key = Cgen_names.constructor_key
let c_string = Cgen_names.c_string
let c_bytes = Cgen_names.c_bytes
let clean_number = Cgen_names.clean_number

