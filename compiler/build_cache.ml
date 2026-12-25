(* Content-addressed build cache.

   A build is keyed by a fingerprint over every checked module
   (name, path and SHA-256 of its source), the build-relevant
   options, the extra linked objects, the C compiler selection and
   the C runtime sources. Identical fingerprints therefore mean the
   generated C, source map and linked artifact would be identical,
   so a hit can be restored without re-running code generation or
   the C compiler. Any source, option or runtime change produces a
   different key: entries are never mutated in place, and a hit is
   only trusted after the stored artifact and generated C re-hash
   to the values recorded in the entry manifest.

   Code generation in Pia is whole-program (one generated C file
   for the checked module graph), so the reusable unit is the whole
   build artifact keyed by the per-module hashes, not a per-module
   object file. [pia build --object] entries are cached the same
   way, keyed additionally by object mode. *)

let schema = 1

type config = { enabled : bool; dir : string option }

let env_flag name =
  match Sys.getenv_opt name with
  | Some value ->
      let value = String.lowercase_ascii (String.trim value) in
      value = "1" || value = "true" || value = "yes"
  | None -> false

let config ~enabled ~dir =
  { enabled = enabled && not (env_flag "PIA_NO_CACHE"); dir }

let debug message =
  if env_flag "PIA_CACHE_DEBUG" then Printf.eprintf "pia cache: %s\n%!" message

let resolve_dir config ~source_name =
  if not config.enabled then None
  else
    let non_empty = function
      | Some value when value <> "" -> Some value
      | _ -> None
    in
    let from_xdg =
      Option.map
        (fun base -> Filename.concat base "pia")
        (non_empty (Sys.getenv_opt "XDG_CACHE_HOME"))
    in
    let from_home =
      Option.map
        (fun home -> Filename.concat (Filename.concat home ".cache") "pia")
        (non_empty (Sys.getenv_opt "HOME"))
    in
    (* SECURITY: no <source>/.pia/cache fallback. A cache shipped
       inside a cloned project would be attacker-controlled: its
       manifest only proves self-consistency, so a poisoned entry
       would be restored as the build artifact. Without a user-level
       cache dir the build cache is simply disabled. *)
    let _ = source_name in
    match non_empty config.dir with
    | Some dir -> Some dir
    | None -> (
        match non_empty (Sys.getenv_opt "PIA_CACHE_DIR") with
        | Some dir -> Some dir
        | None -> (
            match from_xdg with
            | Some dir -> Some dir
            | None -> from_home))

let read_file path =
  try
    let channel = open_in_bin path in
    let contents =
      Fun.protect
        ~finally:(fun () -> close_in_noerr channel)
        (fun () -> really_input_string channel (in_channel_length channel))
    in
    Some contents
  with Sys_error _ -> None

let file_hash path =
  match read_file path with
  | Some contents -> Sha256.hex contents
  | None -> "missing"

let copy_file source dest =
  let source_ch = open_in_bin source in
  Fun.protect
    ~finally:(fun () -> close_in_noerr source_ch)
    (fun () ->
      let output = open_out_bin dest in
      Fun.protect
        ~finally:(fun () -> close_out_noerr output)
        (fun () ->
          let buffer = Bytes.make 65536 ' ' in
          let rec loop () =
            let read = input source_ch buffer 0 (Bytes.length buffer) in
            if read > 0 then (
              output_string output (Bytes.sub_string buffer 0 read);
              loop ())
          in
          loop ()))

let rec mkdir_p path =
  if path = "" || path = Filename.current_dir_name then ()
  else if Sys.file_exists path then ()
  else
    let parent = Filename.dirname path in
    if parent <> path then mkdir_p parent;
    try Sys.mkdir path 0o700 with Sys_error _ -> ()

let remove_tree path =
  let rec remove path =
    if Sys.file_exists path then
      if (Unix.stat path).Unix.st_kind = Unix.S_DIR then (
        Array.iter
          (fun name -> remove (Filename.concat path name))
          (Sys.readdir path);
        try Unix.rmdir path with Unix.Unix_error _ -> ())
      else try Sys.remove path with Sys_error _ -> ()
  in
  try remove path with Unix.Unix_error _ -> ()

let options_fingerprint (options : Check_session.options) =
  let sorted = List.sort_uniq String.compare in
  let paths_fingerprint label paths =
    label ^ "="
    ^ String.concat ","
        (List.map (fun path -> path ^ ":" ^ file_hash path) (sorted paths))
    ^ "\n"
  in
  String.concat ""
    [
      Printf.sprintf "release=%b\n" options.Check_session.release;
      Printf.sprintf "strict=%b\n" options.Check_session.strict;
      Printf.sprintf "no_expose_all=%b\n" options.Check_session.no_expose_all;
      Printf.sprintf "debug_hooks=%b\n" options.Check_session.debug_hooks;
      "unseal=" ^ String.concat "," (sorted options.Check_session.unseal) ^ "\n";
      paths_fingerprint "trust_root" options.Check_session.trust_roots;
      paths_fingerprint "trust_revoke" options.Check_session.trust_revocations;
    ]

let fingerprint ~version ~options ~modules ~object_mode ~extra_objects
    ~runtime_fingerprint =
  let module_lines =
    modules
    |> List.map (fun (name, path, source) ->
           name ^ "\000" ^ path ^ "\000" ^ Sha256.hex source)
    |> List.sort_uniq String.compare
  in
  let extra_lines =
    (extra_objects
    |> List.map (fun path -> path ^ ":" ^ file_hash path)
    |> List.sort_uniq String.compare)
    @ []
  in
  let buffer = Buffer.create 1024 in
  Buffer.add_string buffer (Printf.sprintf "pia-build-cache-v%d\n" schema);
  Buffer.add_string buffer ("version=" ^ version ^ "\n");
  Buffer.add_string buffer (Printf.sprintf "object_mode=%b\n" object_mode);
  Buffer.add_string buffer (options_fingerprint options);
  Buffer.add_string buffer ("runtime=" ^ runtime_fingerprint ^ "\n");
  (match Sys.getenv_opt "CC" with
  | Some compiler when compiler <> "" ->
      Buffer.add_string buffer ("cc=" ^ compiler ^ "\n")
  | _ -> Buffer.add_string buffer "cc=cc\n");
  List.iter
    (fun line -> Buffer.add_string buffer ("extra=" ^ line ^ "\n"))
    extra_lines;
  List.iter
    (fun line -> Buffer.add_string buffer ("module=" ^ line ^ "\n"))
    module_lines;
  Sha256.hex (Buffer.contents buffer)

type entry = {
  entry_dir : string;
  artifact_name : string;
  generated_name : string;
  map_name : string;
}

let mode_name object_mode = if object_mode then "object" else "execute"
let manifest_path entry_dir = Filename.concat entry_dir "manifest.json"

let write_string path contents =
  let channel = open_out_bin path in
  Fun.protect
    ~finally:(fun () -> close_out_noerr channel)
    (fun () -> output_string channel contents)

let lookup_entry config ~source_name key ~object_mode =
  match resolve_dir config ~source_name with
  | None -> None
  | Some dir -> (
      let entry_dir = Filename.concat dir key in
      let artifact = Filename.concat entry_dir "artifact" in
      let generated = Filename.concat entry_dir "generated.c" in
      let map = Filename.concat entry_dir "generated.c.map.json" in
      let manifest = manifest_path entry_dir in
      if
        not
          (Sys.file_exists artifact && Sys.file_exists generated
         && Sys.file_exists manifest)
      then None
      else
        match read_file manifest with
        | None -> None
        | Some contents -> (
            try
              let json = Json.parse contents in
              let get_string name =
                Option.bind (Json.get name json) Json.as_string
              in
              let valid =
                get_string "key" = Some key
                && get_string "mode" = Some (mode_name object_mode)
                && Option.bind (Json.get "schema" json) Json.as_int
                   = Some schema
                && get_string "artifact_sha256" = Some (file_hash artifact)
                && get_string "generated_c_sha256" = Some (file_hash generated)
                &&
                match get_string "map_sha256" with
                | None -> true
                | Some recorded ->
                    (not (Sys.file_exists map)) || file_hash map = recorded
              in
              if valid then (
                debug ("hit " ^ key);
                Some
                  {
                    entry_dir;
                    artifact_name = artifact;
                    generated_name = generated;
                    map_name = map;
                  })
              else (
                debug ("entry failed verification " ^ key);
                None)
            with Json.Parse_error _ -> None))

let restore entry ~object_mode ~output_path =
  let generated_c = output_path ^ ".c" in
  let map_path = generated_c ^ ".map.json" in
  let copy_to source dest executable =
    (* Unique O_EXCL temp file: a predictable "<dest>.pia-cache-tmp"
       name in a project-writable directory is a symlink-planting
       vector for the restore write. *)
    let tmp =
      Filename.temp_file ~temp_dir:(Filename.dirname dest) "pia-cache-" ".tmp"
    in
    copy_file source tmp;
    (try Sys.remove dest with Sys_error _ -> ());
    Sys.rename tmp dest;
    if executable then ignore (Unix.chmod dest 0o755)
  in
  copy_to entry.generated_name generated_c false;
  if Sys.file_exists entry.map_name then copy_to entry.map_name map_path false;
  copy_to entry.artifact_name output_path (not object_mode)

let unique_tmp_dir parent key =
  let rec attempt index =
    let candidate =
      Filename.concat parent (key ^ ".tmp." ^ string_of_int index)
    in
    if Sys.file_exists candidate then attempt (index + 1)
    else
      try
        Sys.mkdir candidate 0o700;
        candidate
      with Sys_error _ -> attempt (index + 1)
  in
  attempt 0

let store config ~source_name key ~object_mode ~artifact ~generated_c
    ~generated_map =
  match resolve_dir config ~source_name with
  | None -> false
  | Some dir -> (
      try
        mkdir_p dir;
        let entry_dir = Filename.concat dir key in
        match lookup_entry config ~source_name key ~object_mode with
        | Some _ -> true
        | None -> (
            if Sys.file_exists entry_dir then remove_tree entry_dir;
            let tmp = unique_tmp_dir dir key in
            let cleanup () = remove_tree tmp in
            try
              copy_file artifact (Filename.concat tmp "artifact");
              copy_file generated_c (Filename.concat tmp "generated.c");
              let map_sha256 =
                if Sys.file_exists generated_map then (
                  copy_file generated_map
                    (Filename.concat tmp "generated.c.map.json");
                  file_hash generated_map)
                else ""
              in
              let manifest =
                Json.render
                  (Json.Obj
                     [
                       ("schema", Json.Int schema);
                       ("key", Json.Str key);
                       ("mode", Json.Str (mode_name object_mode));
                       ("artifact_sha256", Json.Str (file_hash artifact));
                       ("generated_c_sha256", Json.Str (file_hash generated_c));
                       ("map_sha256", Json.Str map_sha256);
                     ])
              in
              write_string (manifest_path tmp) (manifest ^ "\n");
              Sys.rename tmp entry_dir;
              debug ("stored " ^ key);
              true
            with Sys_error _ | Unix.Unix_error _ ->
              cleanup ();
              false)
      with Sys_error _ | Unix.Unix_error _ -> false)

let entry_dirs dir =
  if not (Sys.file_exists dir) then []
  else
    Array.fold_left
      (fun accumulated name ->
        let path = Filename.concat dir name in
        if try (Unix.stat path).Unix.st_kind = Unix.S_DIR with _ -> false then
          path :: accumulated
        else accumulated)
      [] (Sys.readdir dir)

let info config ~source_name =
  match resolve_dir config ~source_name with
  | None -> None
  | Some dir ->
      let entries = entry_dirs dir in
      let total = ref 0 in
      List.iter
        (fun entry_dir ->
          Array.iter
            (fun name ->
              let path = Filename.concat entry_dir name in
              try total := !total + (Unix.stat path).Unix.st_size with _ -> ())
            (Sys.readdir entry_dir))
        entries;
      Some (dir, List.length entries, !total)

let clear config ~source_name =
  match resolve_dir config ~source_name with
  | None -> Error "build cache is disabled"
  | Some dir ->
      if not (Sys.file_exists dir) then Ok 0
      else
        let entries = entry_dirs dir in
        List.iter remove_tree entries;
        Ok (List.length entries)
