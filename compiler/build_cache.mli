(* Content-addressed cache for whole-program build artifacts.
   See build_cache.ml for the fingerprint and verification rules. *)

type config = { enabled : bool; dir : string option }

val config : enabled:bool -> dir:string option -> config

(* Effective cache directory: explicit configuration, then
   [PIA_CACHE_DIR], then [$XDG_CACHE_HOME/pia], then
   [~/.cache/pia]. There is deliberately no [<source
   directory>/.pia/cache] fallback (a project-shipped cache is
   attacker-controlled). [None] when the cache is disabled
   ([enabled = false], [PIA_NO_CACHE] is set, or no user-level
   cache directory is configured). *)
val resolve_dir : config -> source_name:string -> string option
val file_hash : string -> string

(* Fingerprint of a build: compiler version, build-relevant
   options, [CC] selection, C runtime sources, extra linked
   objects and, per checked module, its name, path and source
   hash. Modules are deduplicated by those triples. *)
val fingerprint :
  version:string ->
  options:Check_session.options ->
  modules:(string * string * string) list ->
  object_mode:bool ->
  extra_objects:string list ->
  runtime_fingerprint:string ->
  string

type entry

(* [Some entry] only when a manifest exists for [key] and the
   stored artifact and generated C re-hash to the manifest values. *)
val lookup_entry :
  config -> source_name:string -> string -> object_mode:bool -> entry option

val restore : entry -> object_mode:bool -> output_path:string -> unit

(* Best-effort store; [false] on any IO problem. Never overwrites
   a valid existing entry. *)
val store :
  config ->
  source_name:string ->
  string ->
  object_mode:bool ->
  artifact:string ->
  generated_c:string ->
  generated_map:string ->
  bool

(* Cache directory, entry count and total stored bytes. *)
val info : config -> source_name:string -> (string * int * int) option
val clear : config -> source_name:string -> (int, string) result
