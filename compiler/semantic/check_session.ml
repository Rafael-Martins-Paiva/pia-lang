type options = {
  release : bool;
  strict : bool;
  unseal : string list;
  legacy_visibility : bool;
  no_expose_all : bool;
  emit_object : bool;
  debug_hooks : bool;
  trust_roots : string list;
  trust_revocations : string list;
  sign_key_path : string option;
  cache_enabled : bool;
  cache_dir : string option;
}

let default_options =
  {
    release = false;
    strict = false;
    unseal = [];
    legacy_visibility = false;
    no_expose_all = false;
    emit_object = false;
    debug_hooks = false;
    trust_roots = [];
    trust_revocations = [];
    sign_key_path = None;
    cache_enabled = true;
    cache_dir = None;
  }

(* Single owner of the mutable state that used to be scattered as
   module-level refs (checker span, unseal list, MIR fresh counters).
   begin_compilation is the one reset point per top-level compilation;
   counters are only reset at depth zero so nested lowering keeps its
   numbering. Threading this state through every signature is the
   follow-up; until then this module is the confinement boundary. *)

let current_span = ref None
let unseal_modules = ref []

(* Diagnostics emitted during a compilation that do not fail it (severity
   warning), accumulated newest-first and drained (reversed) by the driver
   into Checker.result.warnings. *)
let warnings : Diagnostic.t list ref = ref []

(* Monotonic across compilations: type-var ids must never be reused while
   an interleaved compilation may still hold them. *)
let fresh_tyvar_counter = ref 0

let fresh_depth = ref 0
let fresh_counter = ref 0
let ssa_depth = ref 0
let ssa_counter = ref 0

let begin_compilation ~unseal =
  current_span := None;
  unseal_modules := unseal;
  warnings := [];
  if !fresh_depth = 0 then fresh_counter := 0;
  if !ssa_depth = 0 then ssa_counter := 0

let fresh_temp prefix =
  incr fresh_counter;
  "$" ^ prefix ^ string_of_int !fresh_counter

let with_fresh_counter f =
  if !fresh_depth = 0 then (
    fresh_counter := 0;
    incr fresh_depth;
    let result =
      try f ()
      with exn ->
        decr fresh_depth;
        raise exn
    in
    decr fresh_depth;
    result)
  else f ()

let with_ssa_counter f =
  if !ssa_depth = 0 then (
    ssa_counter := 0;
    incr ssa_depth;
    let result =
      try f ()
      with exn ->
        decr ssa_depth;
        raise exn
    in
    decr ssa_depth;
    result)
  else f ()

let ssa_fresh_name original =
  incr ssa_counter;
  "$mir_ssa_" ^ string_of_int !ssa_counter ^ "_" ^ original
