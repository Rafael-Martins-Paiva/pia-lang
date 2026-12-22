type options = {
  release : bool;
  strict : bool;
  unseal : string list;
  no_expose_all : bool;
  emit_object : bool;
  debug_hooks : bool;
  trust_roots : string list;
  trust_revocations : string list;
  sign_key_path : string option;
  cache_enabled : bool;
  cache_dir : string option;
  extra_c_files : string list;
}

val default_options : options

val current_span : Span.t option ref
val unseal_modules : string list ref
val warnings : Diagnostic.t list ref
val fresh_tyvar_counter : int ref

val begin_compilation : unseal:string list -> unit

val fresh_temp : string -> string
val with_fresh_counter : (unit -> 'a) -> 'a
val with_ssa_counter : (unit -> 'a) -> 'a
val ssa_fresh_name : string -> string
