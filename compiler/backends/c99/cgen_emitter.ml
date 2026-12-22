type finalizer_scope = Cgen_exceptions.finalizer_scope = {
  frame : string;
  statements : Mir_types.mir_statement list;
}

(* Source-map entries are recorded against the buffer currently being
   filled: the main output, or a temporary segment (closure body) that
   is later appended to the auxiliary buffer. Finalization resolves
   segment-relative lines to absolute generated-C lines once the
   auxiliary flush point is known. *)
type source_entry = Main_line of int | Aux_segment_line of int * int

type emitter = {
  mutable output : Buffer.t;
  auxiliary : Buffer.t;
  mutable temp_counter : int;
  mutable exn_frames : string list;
  mutable finalizers : finalizer_scope list;
  mutable current_dictionary_params : string list;
  mutable current_function_name : string option;
  mutable current_param_names : string list;
  mutable no_tail_call_depth : int;
  mono_clones : (string, string) Hashtbl.t;
  mono_value_clones : (string, unit) Hashtbl.t;
  mutable inline_functions : (string * Mir_inline_named.inline_candidate) list;
  mutable output_lines : int;
  mutable auxiliary_lines : int;
  mutable source_map : (source_entry * Span.t) list;
  mutable aux_segments : (int * int) list;
  mutable aux_segment_counter : int;
  mutable recording_segment : int option;
  mutable debug_hooks : bool;
}

let create_emitter () =
  {
    output = Buffer.create 8192;
    auxiliary = Buffer.create 8192;
    temp_counter = 0;
    exn_frames = [];
    finalizers = [];
    current_dictionary_params = [];
    current_function_name = None;
    current_param_names = [];
    no_tail_call_depth = 1;
    mono_clones = Hashtbl.create 16;
    mono_value_clones = Hashtbl.create 16;
    inline_functions = [];
    output_lines = 0;
    auxiliary_lines = 0;
    source_map = [];
    aux_segments = [];
    aux_segment_counter = 0;
    recording_segment = None;
    debug_hooks = false;
  }

let count_newlines text =
  let count = ref 0 in
  String.iter (fun char -> if char = '\n' then incr count) text;
  !count

let emit emitter text =
  Buffer.add_string emitter.output text;
  Buffer.add_char emitter.output '\n';
  emitter.output_lines <- emitter.output_lines + 1 + count_newlines text

let emitf emitter format = Printf.ksprintf (emit emitter) format

let emit_aux emitter text =
  Buffer.add_string emitter.auxiliary text;
  Buffer.add_char emitter.auxiliary '\n';
  emitter.auxiliary_lines <-
    emitter.auxiliary_lines + 1 + count_newlines text

let emitf_aux emitter format = Printf.ksprintf (emit_aux emitter) format

let record_span emitter span =
  let entry =
    match emitter.recording_segment with
    | None -> Main_line (emitter.output_lines + 1)
    | Some segment_id ->
        Aux_segment_line (segment_id, emitter.output_lines + 1)
  in
  emitter.source_map <- (entry, span) :: emitter.source_map

(* Begin a temporary-buffer segment (closure body): lines counted from
   the swapped output buffer are segment-relative until finalized. *)
let begin_aux_segment emitter =
  let segment_id = emitter.aux_segment_counter + 1 in
  emitter.aux_segment_counter <- segment_id;
  let saved_lines = emitter.output_lines in
  let saved_segment = emitter.recording_segment in
  emitter.output_lines <- 0;
  emitter.recording_segment <- Some segment_id;
  (segment_id, saved_lines, saved_segment)

let end_aux_segment emitter (_id, saved_lines, saved_segment) =
  emitter.output_lines <- saved_lines;
  emitter.recording_segment <- saved_segment

(* Append a rendered temporary segment to the auxiliary buffer,
   registering where its first line lands (auxiliary-relative). *)
let append_aux_segment emitter segment_id text =
  emitter.aux_segments <-
    (segment_id, emitter.auxiliary_lines + 1) :: emitter.aux_segments;
  Buffer.add_string emitter.auxiliary text;
  emitter.auxiliary_lines <- emitter.auxiliary_lines + count_newlines text;
  if text = "" || text.[String.length text - 1] <> '\n' then (
    Buffer.add_char emitter.auxiliary '\n';
    emitter.auxiliary_lines <- emitter.auxiliary_lines + 1)

(* Resolve recorded entries to absolute generated-C lines. [flush_base]
   is the main-buffer line count just before the auxiliary contents are
   appended to the output. *)
let finalize_source_map emitter ~flush_base =
  let segment_start segment_id =
    match List.assoc_opt segment_id emitter.aux_segments with
    | Some start -> start
    | None -> 1
  in
  let entries =
    List.map
      (fun (entry, span) ->
        let generated_line =
          match entry with
          | Main_line line -> line
          | Aux_segment_line (segment_id, line) ->
              flush_base + segment_start segment_id + line - 1
        in
        (generated_line, span))
      emitter.source_map
  in
  List.sort
    (fun (left_line, _) (right_line, _) -> compare left_line right_line)
    entries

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

