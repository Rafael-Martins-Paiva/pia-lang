(* Local project/lockfile support (phase 1 of docs/PACKAGES.md):
   `pia.toml` manifests with path dependencies and string-array
   permission grants, `pia.lock` (JSON) pinning exact dependency
   checksums (sha256 over the sorted .pia/.piai tree), and hash
   verification integrated into loader checks. Git sources clone
   into the pion cache (rev-keyed) and pin the resolved commit in
   the lock; registry sources and signature verification are
   later phases. *)

type dependency = {
  dep_name : string;
  dep_path_text : string option;
  dep_git_url : string option;
  dep_git_rev : string option;
  dep_registry : string option;
  dep_version_req : string option;
  dep_root : string;
}

type grant = { grant_verb : string; grant_scopes : string list }

type project = {
  project_root : string;
  toml_path : string;
  lock_path : string;
  package_name : string;
  package_version : string;
  (* [package] src: import root of this package's own modules.
     [None] is the convention default: the manifest directory. *)
  package_src : string option;
  dependencies : dependency list;
  grants : (string * grant list) list;
  strict : bool option;
  workspace_members : string list;
}

type lock_entry = {
  entry_name : string;
  entry_version : string;
  entry_path_text : string;
  entry_source_kind : string;
  entry_git_url : string;
  entry_git_rev : string;
  entry_registry : string;
  entry_checksum : string;
  entry_contract_checksum : string;
}

type lock_file = { lock_dependencies : lock_entry list }

let lock_error path message =
  Diagnostic.error ~code:"E_LOCK" ~message ~span:(Span.empty ~file:path) ()

let read_file path =
  try
    let channel = open_in_bin path in
    let contents =
      Fun.protect
        ~finally:(fun () -> close_in_noerr channel)
        (fun () -> really_input_string channel (in_channel_length channel))
    in
    Ok contents
  with Sys_error message -> Error message

(* ---- manifest security validators -------------------------------------
   These run on the raw pia.toml of any project being checked — the
   manifest is attacker-controlled input in the clone-a-repo threat
   model, so dependency names/URLs/revs are validated here, at load
   time, before anything shells out to git/curl with them. (They used
   to live near the `pion add` helpers at the bottom of the file and
   were never applied to manifests read from disk.) *)

let valid_dependency_name name =
  let length = String.length name in
  let is_name_char c =
    (c >= 'a' && c <= 'z')
    || (c >= 'A' && c <= 'Z')
    || (c >= '0' && c <= '9')
    || c = '_' || c = '-'
  in
  length > 0
  && (match name.[0] with 'a' .. 'z' | 'A' .. 'Z' | '_' -> true | _ -> false)
  &&
  let rec loop index =
    index >= length || (is_name_char name.[index] && loop (index + 1))
  in
  loop 1

let valid_git_url url =
  let length = String.length url in
  (* Reject git's `ext::command` transport (and any `proto::` prefix
     before the first '/'): the "URL" would be executed as a shell
     command by `git clone`. *)
  let has_transport_prefix =
    let rec find i =
      if i + 1 >= length then false
      else if url.[i] = ':' && url.[i + 1] = ':' then true
      else if url.[i] = '/' then false
      else find (i + 1)
    in
    find 0
  in
  length > 0
  && url.[0] <> '-'
  && not has_transport_prefix
  &&
  let rec loop index =
    index >= length
    ||
    let c = url.[index] in
    c <> ' ' && c <> '\t' && c <> '"' && c <> '\'' && c <> '\n' && c <> '\r'
    && c <> '\\'
    && loop (index + 1)
  in
  loop 0

let valid_git_rev rev =
  let length = String.length rev in
  length > 0
  && rev.[0] <> '-'
  && rev.[0] <> '.'
  && (not (String.contains rev ' '))
  &&
  let rec no_double_dot index =
    index + 1 >= length
    || (not (rev.[index] = '.' && rev.[index + 1] = '.'))
       && no_double_dot (index + 1)
  in
  no_double_dot 0
  &&
  let rec loop index =
    index >= length
    ||
    let c = rev.[index] in
    ((c >= 'a' && c <= 'z')
    || (c >= 'A' && c <= 'Z')
    || (c >= '0' && c <= '9')
    || c = '.' || c = '_' || c = '-' || c = '/')
    && loop (index + 1)
  in
  loop 0

(* ---- minimal TOML subset ---------------------------------------------- *)

type toml_value =
  | Toml_string of string
  | Toml_bool of bool
  | Toml_array of string list
  | Toml_table of (string * toml_value) list
  | Toml_raw of string

type toml_parse_error = { line : int; column : int; message : string }

let parse_toml_value text =
  let length = String.length text in
  let index = ref 0 in
  let fail_at message =
    let column = !index + 1 in
    Error { line = 0; column; message }
  in
  let skip_ws () =
    while !index < length && (text.[!index] = ' ' || text.[!index] = '\t') do
      incr index
    done
  in
  let peek () = if !index < length then Some text.[!index] else None in
  let parse_string () =
    (* at opening quote *)
    incr index;
    let buffer = Buffer.create 16 in
    let rec loop () =
      if !index >= length then Error "unterminated string"
      else
        match text.[!index] with
        | '"' ->
            incr index;
            Ok (Buffer.contents buffer)
        | '\\' ->
            incr index;
            if !index >= length then Error "unterminated escape"
            else (
              (match text.[!index] with
              | 'n' -> Buffer.add_char buffer '\n'
              | 't' -> Buffer.add_char buffer '\t'
              | 'r' -> Buffer.add_char buffer '\r'
              | c -> Buffer.add_char buffer c);
              incr index;
              loop ())
        | c ->
            Buffer.add_char buffer c;
            incr index;
            loop ()
    in
    loop ()
  in
  let rec parse_value () =
    skip_ws ();
    match peek () with
    | Some '"' -> (
        match parse_string () with
        | Ok value -> Ok (Toml_string value)
        | Error message -> fail_at message)
    | Some '{' ->
        incr index;
        let rec fields acc =
          skip_ws ();
          match peek () with
          | Some '}' ->
              incr index;
              Ok (Toml_table (List.rev acc))
          | Some _ ->
              skip_ws ();
              let start = !index in
              while
                !index < length && text.[!index] <> '=' && text.[!index] <> ','
              do
                incr index
              done;
              let key = String.trim (String.sub text start (!index - start)) in
              if peek () <> Some '=' then fail_at "expected `=` in table"
              else (
                incr index;
                match parse_value () with
                | Error _ as failure -> failure
                | Ok value -> (
                    skip_ws ();
                    match peek () with
                    | Some ',' ->
                        incr index;
                        fields ((key, value) :: acc)
                    | Some '}' ->
                        incr index;
                        Ok (Toml_table ((key, value) :: acc))
                    | _ -> fail_at "expected `,` or `}` in table"))
          | None -> fail_at "unterminated inline table"
        in
        fields []
    | Some '[' ->
        incr index;
        let rec items acc =
          skip_ws ();
          match peek () with
          | Some ']' ->
              incr index;
              Ok (Toml_array (List.rev acc))
          | Some '"' -> (
              match parse_string () with
              | Error message -> fail_at message
              | Ok value -> (
                  skip_ws ();
                  match peek () with
                  | Some ',' ->
                      incr index;
                      items (value :: acc)
                  | Some ']' ->
                      incr index;
                      Ok (Toml_array (value :: acc))
                  | _ -> fail_at "expected `,` or `]` in array"))
          | _ -> fail_at "expected string in array"
        in
        items []
    | Some _ ->
        let start = !index in
        while
          !index < length
          && not (List.mem text.[!index] [ ','; '}'; '#'; '\n' ])
        do
          incr index
        done;
        let raw = String.trim (String.sub text start (!index - start)) in
        Ok
          (match raw with
          | "true" -> Toml_bool true
          | "false" -> Toml_bool false
          | _ -> Toml_raw raw)
    | None -> fail_at "expected value"
  in
  parse_value ()

let strip_comment line =
  let result = Buffer.create (String.length line) in
  let index = ref 0 in
  let in_string = ref false in
  while !index < String.length line do
    let char = line.[!index] in
    if char = '"' then in_string := not !in_string;
    if char = '#' && not !in_string then index := String.length line
    else (
      Buffer.add_char result char;
      incr index)
  done;
  Buffer.contents result

let parse_toml path contents =
  let lines = String.split_on_char '\n' contents in
  let sections : (string list * (string * toml_value) list ref) list ref =
    ref []
  in
  let current : (string list * (string * toml_value) list ref) option ref =
    ref None
  in
  let error_at line_no message =
    Error
      [
        Diagnostic.error ~code:"E_LOCK"
          ~message:(path ^ ":" ^ string_of_int line_no ^ ": " ^ message)
          ~span:(Span.point ~file:path ~line:line_no ~column:1 ~offset:0)
          ();
      ]
  in
  let rec process index =
    if index >= List.length lines then Ok ()
    else
      let raw_line = strip_comment (List.nth lines index) in
      let line = String.trim raw_line in
      let line_no = index + 1 in
      if line = "" then process (index + 1)
      else if String.starts_with ~prefix:"[" line then (
        if not (String.ends_with ~suffix:"]" line) then
          error_at line_no "malformed section header"
        else
          let header =
            String.sub line 1 (String.length line - 2) |> String.trim
          in
          let components =
            List.map String.trim (String.split_on_char '.' header)
          in
          if List.exists (fun component -> component = "") components then
            error_at line_no "malformed section header"
          else
            let entry = (components, ref []) in
            sections := entry :: !sections;
            current := Some entry;
            process (index + 1))
      else
        let eq_index =
          let rec scan index in_string =
            if index >= String.length line then None
            else
              match line.[index] with
              | '"' -> scan (index + 1) (not in_string)
              | '=' when not in_string -> Some index
              | _ -> scan (index + 1) in_string
          in
          scan 0 false
        in
        match eq_index with
        | None -> error_at line_no "expected `key = value`"
        | Some eq_index -> (
            let key = String.sub line 0 eq_index |> String.trim in
            let value_text =
              String.sub line (eq_index + 1) (String.length line - eq_index - 1)
            in
            match parse_toml_value value_text with
            | Error parse_error -> error_at line_no parse_error.message
            | Ok value -> (
                match !current with
                | None ->
                    let entry = ([], ref [ (key, value) ]) in
                    sections := entry :: !sections;
                    current := Some entry;
                    process (index + 1)
                | Some (_, fields) ->
                    fields := (key, value) :: !fields;
                    process (index + 1)))
  in
  match process 0 with
  | Ok () ->
      Ok
        (List.rev_map
           (fun (components, fields) -> (components, List.rev !fields))
           !sections)
  | Error _ as failure -> failure

let section_fields sections name =
  match
    List.find_opt (fun (components, _) -> components = [ name ]) sections
  with
  | Some (_, fields) -> fields
  | None -> []

let string_field fields key =
  match List.assoc_opt key fields with
  | Some (Toml_string value) -> Some value
  | Some (Toml_raw value) -> Some value
  | _ -> None

let is_existing_directory path =
  try Sys.is_directory path with Sys_error _ -> false

let vendor_dep_root root name =
  Filename.concat (Filename.concat root ".pion/vendor") name

let resolve_relative root path =
  if Filename.is_relative path then Filename.concat root path else path

let pion_cache_dir () =
  match Sys.getenv_opt "PIA_PION_CACHE" with
  | Some value when value <> "" -> value
  | _ -> (
      match Sys.getenv_opt "XDG_CACHE_HOME" with
      | Some value when value <> "" -> Filename.concat value "pion"
      | _ -> (
          match Sys.getenv_opt "HOME" with
          | Some home -> Filename.concat (Filename.concat home ".cache") "pion"
          | None -> Filename.concat ".pion" "cache"))

(* ---- version requirements (registry solver, minimal) ------------- *)

let parse_version text =
  let text =
    if String.length text > 0 && text.[0] = 'v' then
      String.sub text 1 (String.length text - 1)
    else text
  in
  let parts = String.split_on_char '.' text in
  let rec collect = function
    | [] -> Some []
    | part :: rest -> (
        let rec digits index =
          index >= String.length part
          || (part.[index] >= '0' && part.[index] <= '9' && digits (index + 1))
        in
        if part = "" || not (digits 0) then None
        else
          match int_of_string_opt part with
          | Some value -> (
              match collect rest with
              | Some tail -> Some (value :: tail)
              | None -> None)
          | None -> None)
  in
  collect parts

let pad_version parts =
  let rec pad_to count values =
    if List.length values >= count then values else pad_to count (values @ [ 0 ])
  in
  pad_to 3 parts

let compare_version_parts left right =
  let rec loop left right =
    match (left, right) with
    | [], [] -> 0
    | [], 0 :: rest -> loop [] rest
    | 0 :: rest, [] -> loop rest []
    | [], _ :: _ -> -1
    | _ :: _, [] -> 1
    | a :: rest_a, b :: rest_b ->
        if a <> b then compare a b else loop rest_a rest_b
  in
  loop (pad_version left) (pad_version right)

let version_satisfies req version =
  let req = String.trim req in
  let version_parts =
    match parse_version (String.trim version) with
    | Some parts -> parts
    | None -> []
  in
  let satisfies_op op base =
    let comparison = compare_version_parts version_parts (pad_version base) in
    match op with
    | ">=" -> comparison >= 0
    | "<=" -> comparison <= 0
    | ">" -> comparison > 0
    | "<" -> comparison < 0
    | "=" -> comparison = 0
    | _ -> false
  in
  let parse_req value =
    match parse_version value with Some parts -> Some parts | None -> None
  in
  if String.starts_with ~prefix:"^" req then
    match parse_req (String.sub req 1 (String.length req - 1)) with
    | None -> false
    | Some base ->
        let base3 = pad_version base in
        let upper =
          match base3 with
          | major :: minor :: patch :: _ ->
              if major > 0 then [ major + 1; 0; 0 ]
              else if minor > 0 then [ 0; minor + 1; 0 ]
              else [ 0; 0; patch + 1 ]
          | _ -> [ 999999 ]
        in
        compare_version_parts version_parts base3 >= 0
        && compare_version_parts version_parts upper < 0
  else if String.starts_with ~prefix:"~" req then
    match parse_req (String.sub req 1 (String.length req - 1)) with
    | None -> false
    | Some base ->
        let base3 = pad_version base in
        let upper =
          match base3 with
          | major :: minor :: _ -> [ major; minor + 1; 0 ]
          | _ -> [ 999999 ]
        in
        compare_version_parts version_parts base3 >= 0
        && compare_version_parts version_parts upper < 0
  else if
    String.starts_with ~prefix:">=" req || String.starts_with ~prefix:"<=" req
  then
    match parse_req (String.sub req 2 (String.length req - 2)) with
    | Some base -> satisfies_op (String.sub req 0 2) base
    | None -> false
  else if
    String.starts_with ~prefix:">" req
    || String.starts_with ~prefix:"<" req
    || String.starts_with ~prefix:"=" req
  then
    match parse_req (String.sub req 1 (String.length req - 1)) with
    | Some base -> satisfies_op (String.sub req 0 1) base
    | None -> false
  else if req = "*" || req = "" || req = "x" || req = "X" then true
  else if
    String.contains req 'x' || String.contains req 'X'
    || String.contains req '*'
  then
    let req_parts = String.split_on_char '.' req in
    let version3 = pad_version version_parts in
    let rec matches req_parts version_parts =
      match req_parts with
      | [] -> true
      | part :: rest -> (
          match version_parts with
          | [] -> part = "x" || part = "X" || part = "*"
          | component :: rest_components -> (
              if part = "x" || part = "X" || part = "*" then
                matches rest rest_components
              else
                match int_of_string_opt part with
                | Some wanted ->
                    wanted = component && matches rest rest_components
                | None -> false))
    in
    matches req_parts version3
  else
    match parse_req req with
    | Some base -> compare_version_parts version_parts (pad_version base) = 0
    | None -> false

let valid_version_req req =
  let req = String.trim req in
  req <> ""
  && (version_satisfies req "0.0.0"
     || version_satisfies req "1.2.3"
     || req = "*" || req = "x" || req = "X"
     ||
     match parse_version (String.trim req) with
     | Some _ -> true
     | None -> (
         let stripped =
           let rec drop_prefixes text =
             if
               String.starts_with ~prefix:"^" text
               || String.starts_with ~prefix:"~" text
             then drop_prefixes (String.sub text 1 (String.length text - 1))
             else if
               String.starts_with ~prefix:">=" text
               || String.starts_with ~prefix:"<=" text
             then drop_prefixes (String.sub text 2 (String.length text - 2))
             else if
               String.starts_with ~prefix:">" text
               || String.starts_with ~prefix:"<" text
               || String.starts_with ~prefix:"=" text
             then drop_prefixes (String.sub text 1 (String.length text - 1))
             else text
           in
           drop_prefixes req
         in
         match parse_version stripped with
         | Some _ -> true
         | None ->
             (* wildcard forms like 1.2.x *)
             let parts = String.split_on_char '.' stripped in
             List.for_all
               (fun part ->
                 part = "x" || part = "X" || part = "*"
                 ||
                 match parse_version part with Some _ -> true | None -> false)
               parts
             && parts <> []))

(* Registry layout: <registry_dir>/<name>/<version>/... where a
   version directory is a package tree (its own pia.toml + sources).
   The default registry lives under the pion cache; an explicit
   registry value is a directory path (relative to the declaring
   project). Resolution picks the highest version satisfying the
   requirement. *)
let registry_root_dir root registry_text =
  match registry_text with
  | "default" | "" -> Filename.concat (pion_cache_dir ()) "registry"
  | path -> resolve_relative root path

(* SECURITY: plaintext http:// registries are refused — package
   metadata and sources fetched over http:// are a MITM supply chain.
   Only https:// registries are fetched (manifests declaring http://
   are rejected at load time as well). *)
let is_http_registry registry_text =
  String.starts_with ~prefix:"https://" registry_text

let fetch_url_to_file url dest =
  (* mkdir_p is defined later in the file; inline a local version *)
  let rec mkdir_p_local dir =
    if dir = "" || dir = "." || dir = "/" || Sys.file_exists dir then ()
    else (
      (match Filename.dirname dir with
      | parent when parent <> dir -> mkdir_p_local parent
      | _ -> ());
      try Sys.mkdir dir 0o755 with Sys_error _ -> ())
  in
  mkdir_p_local (Filename.dirname dest);
  (* --proto '=https' refuses redirects/protocol downgrades to
     plaintext; --max-filesize bounds a hostile/broken registry's
     ability to fill the disk (index/source files are small). *)
  Sys.command
    ("curl -fsSL --proto '=https' --tlsv1.2 --max-time 30 \
      --max-filesize 33554432 "
     ^ Filename.quote url ^ " -o " ^ Filename.quote dest)
  = 0

let http_registry_mirror_dir registry_text name =
  let digest = Sha256.sha256_hex registry_text in
  Filename.concat
    (Filename.concat
       (Filename.concat (pion_cache_dir ()) "registry-http")
       digest)
    name

let ensure_http_registry_package registry_text name reqs =
  let base =
    let text = registry_text in
    let len = String.length text in
    if len > 1 && text.[len - 1] = '/' then String.sub text 0 (len - 1)
    else text
  in
  let mirror = http_registry_mirror_dir registry_text name in
  let index_dest = Filename.concat mirror "index.txt" in
  let index_fresh =
    match try Some (Unix.stat index_dest) with Unix.Unix_error _ -> None with
    | Some st ->
        let ttl =
          match Sys.getenv_opt "PIA_REGISTRY_TTL_SECS" with
          | Some value -> (
              match int_of_string_opt value with
              | Some seconds when seconds >= 0 -> float_of_int seconds
              | _ -> 300.0)
          | None -> 300.0
        in
        Unix.gettimeofday () -. st.Unix.st_mtime < ttl
    | None -> false
  in
  let fetched_index =
    index_fresh
    || fetch_url_to_file (base ^ "/" ^ name ^ "/index.txt") index_dest
  in
  if not fetched_index then None
  else
    match read_file index_dest with
    | Error _ -> None
    | Ok contents -> (
        let versions =
          List.filter_map
            (fun line ->
              let line = String.trim line in
              if line <> "" && parse_version line <> None then Some line
              else None)
            (String.split_on_char '\n' contents)
        in
        let satisfying =
          List.filter
            (fun version ->
              List.for_all (fun req -> version_satisfies req version) reqs)
            versions
        in
        match satisfying with
        | [] -> None
        | first :: rest -> (
            let best =
              List.fold_left
                (fun best candidate ->
                  if
                    compare_version_parts
                      (pad_version (Option.get (parse_version candidate)))
                      (pad_version (Option.get (parse_version best)))
                    > 0
                  then candidate
                  else best)
                first rest
            in
            let version_dir = Filename.concat mirror best in
            let marker = Filename.concat version_dir ".pia-fetched" in
            if Sys.file_exists marker then Some (best, version_dir)
            else
              let files_dest = Filename.concat mirror (best ^ ".files") in
              if
                not
                  (fetch_url_to_file
                     (base ^ "/" ^ name ^ "/" ^ best ^ ".files")
                     files_dest)
              then None
              else
                match read_file files_dest with
                | Error _ -> None
                | Ok files_contents ->
                    let paths =
                      List.filter_map
                        (fun line ->
                          let line = String.trim line in
                          let has_dotdot =
                            List.mem ".." (String.split_on_char '/' line)
                          in
                          if
                            line = "" || String.contains line '\\'
                            || String.starts_with ~prefix:"/" line
                            || has_dotdot
                          then None
                          else Some line)
                        (String.split_on_char '\n' files_contents)
                    in
                    if not (List.mem "pia.toml" paths) then None
                    else
                      let ok =
                        List.for_all
                          (fun path ->
                            fetch_url_to_file
                              (base ^ "/" ^ name ^ "/" ^ best ^ "/" ^ path)
                              (Filename.concat version_dir path))
                          paths
                      in
                      if not ok then None
                      else (
                        (try
                           let channel = open_out_bin marker in
                           close_out channel
                         with Sys_error _ -> ());
                        Some (best, version_dir))))

let resolve_registry_dep_multi root name registry_text reqs =
  if is_http_registry registry_text then
    ensure_http_registry_package registry_text name reqs
  else
    let base = Filename.concat (registry_root_dir root registry_text) name in
    let entries =
      try Array.to_list (Sys.readdir base) with Sys_error _ -> []
    in
    let candidates =
      List.filter_map
        (fun entry ->
          let dir = Filename.concat base entry in
          if Sys.is_directory dir && parse_version entry <> None then Some entry
          else None)
        entries
    in
    let satisfying =
      List.filter
        (fun version ->
          List.for_all (fun req -> version_satisfies req version) reqs)
        candidates
    in
    match satisfying with
    | [] -> None
    | first :: rest ->
        let best =
          List.fold_left
            (fun best candidate ->
              if
                compare_version_parts
                  (pad_version (Option.get (parse_version candidate)))
                  (pad_version (Option.get (parse_version best)))
                > 0
              then candidate
              else best)
            first rest
        in
        Some (best, Filename.concat base best)

let resolve_registry_dep root name registry_text req =
  resolve_registry_dep_multi root name registry_text
    [ Option.value ~default:"*" req ]

let sanitize_rev rev =
  let buffer = Buffer.create (String.length rev) in
  String.iter
    (fun c ->
      if
        (c >= 'a' && c <= 'z')
        || (c >= 'A' && c <= 'Z')
        || (c >= '0' && c <= '9')
        || c = '.' || c = '_' || c = '-'
      then Buffer.add_char buffer c
      else Buffer.add_char buffer '_')
    rev;
  Buffer.contents buffer

let git_cache_root name rev =
  let rev_part =
    match rev with
    | Some value when value <> "" -> sanitize_rev value
    | _ -> "HEAD"
  in
  Filename.concat (Filename.concat (pion_cache_dir ()) name) rev_part

let load_project_at_raw root =
  let toml_path = Filename.concat root "pia.toml" in
  match read_file toml_path with
  | Error message ->
      Error
        [
          Diagnostic.error ~code:"E_IO" ~message
            ~span:(Span.empty ~file:toml_path)
            ();
        ]
  | Ok contents -> (
      match parse_toml toml_path contents with
      | Error _ as failure -> failure
      | Ok sections ->
          let package_fields = section_fields sections "package" in
          let package_name =
            Option.value ~default:"" (string_field package_fields "name")
          in
          let package_version =
            Option.value ~default:"0.0.0"
              (string_field package_fields "version")
          in
          let dependencies =
            List.filter_map
              (fun (key, value) ->
                match value with
                | Toml_table fields -> (
                    match string_field fields "path" with
                    | Some path_text ->
                        Some
                          {
                            dep_name = key;
                            dep_path_text = Some path_text;
                            dep_git_url = None;
                            dep_git_rev = None;
                            dep_registry = None;
                            dep_version_req = string_field fields "version";
                            dep_root = resolve_relative root path_text;
                          }
                    | None -> (
                        match string_field fields "git" with
                        | Some git_url ->
                            let git_rev = string_field fields "rev" in
                            Some
                              {
                                dep_name = key;
                                dep_path_text = None;
                                dep_git_url = Some git_url;
                                dep_git_rev = git_rev;
                                dep_registry = None;
                                dep_version_req = string_field fields "version";
                                dep_root = git_cache_root key git_rev;
                              }
                        | None ->
                            let registry_text =
                              Option.value ~default:"default"
                                (string_field fields "registry")
                            in
                            let version_req = string_field fields "version" in
                            let dep_root =
                              match
                                resolve_registry_dep root key registry_text
                                  version_req
                              with
                              | Some (_version, dir) -> dir
                              | None ->
                                  let vendor = vendor_dep_root root key in
                                  if is_existing_directory vendor then vendor
                                  else ""
                            in
                            Some
                              {
                                dep_name = key;
                                dep_path_text = None;
                                dep_git_url = None;
                                dep_git_rev = None;
                                dep_registry = Some registry_text;
                                dep_version_req = version_req;
                                dep_root;
                              }))
                | Toml_string version_req ->
                    let dep_root =
                      match
                        resolve_registry_dep root key "default"
                          (Some version_req)
                      with
                      | Some (_version, dir) -> dir
                      | None ->
                          let vendor = vendor_dep_root root key in
                          if is_existing_directory vendor then vendor else ""
                    in
                    Some
                      {
                        dep_name = key;
                        dep_path_text = None;
                        dep_git_url = None;
                        dep_git_rev = None;
                        dep_registry = Some "default";
                        dep_version_req = Some version_req;
                        dep_root;
                      }
                | Toml_raw _ | Toml_bool _ | Toml_array _ -> None)
              (section_fields sections "dependencies")
          in
          let grants =
            List.filter_map
              (fun (components, fields) ->
                match components with
                | [ "permissions"; dep_name ] ->
                    Some
                      ( dep_name,
                        List.filter_map
                          (fun (verb, value) ->
                            match value with
                            | Toml_array scopes ->
                                Some
                                  { grant_verb = verb; grant_scopes = scopes }
                            | _ -> None)
                          fields )
                | _ -> None)
              sections
          in
          (* SECURITY: validate the raw manifest before it reaches any
             resolver that shells out (git clone/fetch/checkout, curl).
             A cloned repo's pia.toml is attacker input: an invalid
             dependency name would traverse cache paths, a leading-dash
             or `ext::` git URL would be option/command injection, and
             a plaintext http:// registry is a MITM supply chain. *)
          let invalid_dependency =
            List.find_opt
              (fun dep ->
                not (valid_dependency_name dep.dep_name)
                || (match dep.dep_git_url with
                    | Some url ->
                        not (valid_git_url url)
                        || (match dep.dep_git_rev with
                            | Some rev -> not (valid_git_rev rev)
                            | None -> true)
                    | None -> (
                        match dep.dep_registry with
                        | Some registry ->
                            String.starts_with ~prefix:"http://" registry
                        | None -> false)))
              dependencies
          in
          (match invalid_dependency with
          | Some dep ->
              Error
                [
                  lock_error toml_path
                    ("invalid dependency `" ^ dep.dep_name
                   ^ "` in pia.toml (bad name, git url/rev, or plaintext \
                      http:// registry)");
                ]
          | None ->
              Ok
                {
                  project_root = root;
              toml_path;
              lock_path = Filename.concat root "pia.lock";
              package_name;
              package_version;
              package_src = string_field package_fields "src";
              dependencies;
              grants;
              strict =
                (match
                   List.assoc_opt "strict" (section_fields sections "policy")
                 with
                | Some (Toml_bool true) -> Some true
                | Some (Toml_bool false) -> Some false
                | _ -> None);
              workspace_members =
                (match
                   List.assoc_opt "members"
                     (section_fields sections "workspace")
                 with
                | Some (Toml_array members) -> members
                | _ -> []);
            }))

(* [package] src is a relative import root inside the package: it
   may be "." or nested ("src", "lib/core") but never absolute and
   never escaping the manifest directory through "..". *)
let valid_package_src raw =
  if raw = "" || not (Filename.is_relative raw) then false
  else
    let rec fold depth = function
      | [] -> true
      | ("" | ".") :: rest -> fold depth rest
      | ".." :: rest -> depth > 0 && fold (depth - 1) rest
      | _ :: rest -> fold (depth + 1) rest
    in
    fold 0 (String.split_on_char '/' raw)

let load_project_at root =
  match load_project_at_raw root with
  | Error _ as failure -> failure
  | Ok project -> (
      match project.package_src with
      | Some raw when not (valid_package_src raw) ->
          Error
            [
              lock_error project.toml_path
                ("[package] src = \"" ^ raw
               ^ "\" must be a relative path inside the package directory");
            ]
      | _ -> Ok project)

let discover_project start_dir =
  let rec walk dir =
    let candidate = Filename.concat dir "pia.toml" in
    if Sys.file_exists candidate then
      match load_project_at dir with
      | Ok project -> Ok (Some project)
      | Error _ as failure -> failure
    else
      let parent = Filename.dirname dir in
      if parent = dir then Ok None else walk parent
  in
  let start_dir =
    if Filename.is_relative start_dir then
      Filename.concat (Sys.getcwd ()) start_dir
    else start_dir
  in
  walk start_dir

(* ---- lockfile ---------------------------------------------------------- *)

let lock_entry_json entry =
  let source =
    if entry.entry_source_kind = "registry" then
      Json.Obj
        [
          ("kind", Json.Str "registry");
          ("registry", Json.Str entry.entry_registry);
          ("version", Json.Str entry.entry_git_rev);
          ("path", Json.Str entry.entry_path_text);
        ]
    else if entry.entry_source_kind = "git" then
      Json.Obj
        [
          ("kind", Json.Str "git");
          ("url", Json.Str entry.entry_git_url);
          ("rev", Json.Str entry.entry_git_rev);
          ("path", Json.Str entry.entry_path_text);
        ]
    else
      Json.Obj
        [ ("kind", Json.Str "path"); ("path", Json.Str entry.entry_path_text) ]
  in
  Json.Obj
    [
      ("name", Json.Str entry.entry_name);
      ("version", Json.Str entry.entry_version);
      ("source", source);
      ("checksum", Json.Str entry.entry_checksum);
      ("contract_sha256", Json.Str entry.entry_contract_checksum);
    ]

let render_lock lock =
  Json.render
    (Json.Obj
       [
         ("version", Json.Int 1);
         ( "dependencies",
           Json.Arr (List.map lock_entry_json lock.lock_dependencies) );
       ])
  ^ "\n"

let read_lock path =
  match read_file path with
  | Error message ->
      Error
        [
          Diagnostic.error ~code:"E_IO" ~message ~span:(Span.empty ~file:path)
            ();
        ]
  | Ok contents -> (
      try
        let parsed = Json.parse contents in
        let entries =
          match Json.get "dependencies" parsed with
          | Some (Json.Arr items) ->
              List.filter_map
                (fun item ->
                  let field key =
                    match Json.get key item with
                    | Some (Json.Str value) -> Some value
                    | _ -> None
                  in
                  let field_in source key =
                    match Json.get key source with
                    | Some (Json.Str value) -> Some value
                    | _ -> None
                  in
                  let source_field key =
                    match Json.get "source" item with
                    | Some source -> field_in source key
                    | None -> None
                  in
                  let source_path = source_field "path" in
                  let source_kind =
                    Option.value ~default:"path" (source_field "kind")
                  in
                  let git_url = Option.value ~default:"" (source_field "url") in
                  let git_rev =
                    Option.value ~default:""
                      (match source_field "rev" with
                      | Some _ as value -> value
                      | None -> source_field "version")
                  in
                  let registry_name =
                    Option.value ~default:"" (source_field "registry")
                  in
                  match
                    ( field "name",
                      field "version",
                      source_path,
                      field "checksum" )
                  with
                  | ( Some entry_name,
                      Some entry_version,
                      Some entry_path_text,
                      Some entry_checksum ) ->
                      Some
                        {
                          entry_name;
                          entry_version;
                          entry_path_text;
                          entry_source_kind = source_kind;
                          entry_git_url = git_url;
                          entry_git_rev = git_rev;
                          entry_registry = registry_name;
                          entry_checksum;
                          entry_contract_checksum =
                            (match field "contract_sha256" with
                            | Some value -> value
                            | None -> "");
                        }
                  | _ -> None)
                items
          | _ -> []
        in
        Ok { lock_dependencies = entries }
      with Json.Parse_error message ->
        Error [ lock_error path ("invalid pia.lock: " ^ message) ])

let rec collect_tree_files_depth depth root dir relative accumulated =
  (* Directory depth is bounded so a dependency tree containing a
     symlink cycle cannot make checksum computation recurse forever;
     `Sys.is_directory` follows symlinks. Trees deeper than the bound
     hash only their shallower prefix, which fails lock verification
     rather than hanging. *)
  if depth > 64 then accumulated
  else
    let entries =
      try Array.to_list (Sys.readdir dir) with Sys_error _ -> []
    in
    List.sort String.compare entries
    |> List.fold_left
         (fun accumulated entry ->
           if String.starts_with ~prefix:"." entry || entry = "_build" then
             accumulated
           else
             let path = Filename.concat dir entry in
             let rel =
               if relative = "" then entry
               else relative ^ Filename.dir_sep ^ entry
             in
             if Sys.is_directory path then
               collect_tree_files_depth (depth + 1) root path rel accumulated
             else if
               Filename.check_suffix entry ".pia"
               || Filename.check_suffix entry ".piai"
             then (rel, path) :: accumulated
             else accumulated)
         accumulated

let collect_tree_files root dir relative accumulated =
  collect_tree_files_depth 0 root dir relative accumulated

let tree_checksum root =
  let files =
    List.rev (collect_tree_files root root "" [])
    |> List.sort (fun (left, _) (right, _) -> compare left right)
  in
  let buffer = Buffer.create 8192 in
  List.iter
    (fun (relative, path) ->
      Buffer.add_string buffer relative;
      Buffer.add_char buffer '\000';
      (match read_file path with
      | Ok contents -> Buffer.add_string buffer contents
      | Error _ -> ());
      Buffer.add_char buffer '\000')
    files;
  "sha256:" ^ Sha256.sha256_hex (Buffer.contents buffer)

let dependency_version dep =
  match load_project_at dep.dep_root with
  | Ok project -> project.package_version
  | Error _ -> "0.0.0"

(* Lexical absolute normalisation (no symlink resolution): enough to
   key dependencies by location and to render lock paths relative to
   the top project deterministically. *)
let normalize_absolute path =
  let absolute =
    if Filename.is_relative path then Filename.concat (Sys.getcwd ()) path
    else path
  in
  let components =
    List.filter
      (fun c -> c <> "" && c <> ".")
      (String.split_on_char '/' absolute)
  in
  let rec fold accumulated = function
    | [] -> List.rev accumulated
    | ".." :: rest -> (
        match accumulated with
        | _ :: popped -> fold popped rest
        | [] -> fold [] rest)
    | component :: rest -> fold (component :: accumulated) rest
  in
  "/" ^ String.concat "/" (fold [] components)

let relative_from ~from_abs ~to_abs =
  let from_parts =
    List.filter (fun c -> c <> "") (String.split_on_char '/' from_abs)
  in
  let to_parts =
    List.filter (fun c -> c <> "") (String.split_on_char '/' to_abs)
  in
  let rec common prefix xs ys =
    match (xs, ys) with
    | x :: xs', y :: ys' when x = y -> common (prefix + 1) xs' ys'
    | _ -> (prefix, xs, ys)
  in
  let _, from_rest, to_rest = common 0 from_parts to_parts in
  let ups = List.init (List.length from_rest) (fun _ -> "..") in
  match ups @ to_rest with [] -> "." | parts -> String.concat "/" parts

(* Import root of a package's own modules: the [package] src
   override when declared, otherwise the manifest directory
   itself (the convention default). Always absolute-normalised. *)
let source_root project =
  normalize_absolute
    (Filename.concat project.project_root
       (Option.value ~default:"." project.package_src))

(* Source root for a package directory that may or may not carry
   a manifest: a missing/unreadable manifest means the directory
   itself is the import root (legacy layout). An empty root (an
   unresolved registry dependency) stays empty. *)
let source_root_of_package root =
  if root = "" then ""
  else
    match load_project_at root with
    | Ok project -> source_root project
    | Error _ -> normalize_absolute root

(* sha256 over the sorted .piai artifacts present in the dependency
   tree (empty input hashes to the sha256 of the empty string). The
   tree checksum already covers .pia sources; this field pins the
   contract surface separately so contract drift is visible even when
   a .pia-only change preserves the tree hash layout. *)
let contract_tree_checksum root =
  let files =
    List.rev (collect_tree_files root root "" [])
    |> List.filter (fun (relative, _) -> Filename.check_suffix relative ".piai")
    |> List.sort (fun (left, _) (right, _) -> compare left right)
  in
  let buffer = Buffer.create 8192 in
  List.iter
    (fun (relative, path) ->
      Buffer.add_string buffer relative;
      Buffer.add_char buffer '\000';
      (match read_file path with
      | Ok contents -> Buffer.add_string buffer contents
      | Error _ -> ());
      Buffer.add_char buffer '\000')
    files;
  "sha256:" ^ Sha256.sha256_hex (Buffer.contents buffer)

let mkdir_p path =
  let rec loop dir =
    if dir = "" || dir = "." || dir = "/" || Sys.file_exists dir then ()
    else (
      (match Filename.dirname dir with
      | parent -> if parent <> dir then loop parent);
      try Sys.mkdir dir 0o755 with Sys_error _ -> ())
  in
  loop path

(* ---- git dependency checkouts ------------------------------------------ *)

let git_quote = Filename.quote
(* SECURITY: restrict transports for every git invocation made on
   behalf of a manifest — in particular `ext::` (arbitrary command
   execution as the "transport") is refused by git itself under this
   allowlist, independently of URL validation. *)
let run_git_quiet command =
  Sys.command
    ("GIT_ALLOW_PROTOCOL=https:http:git:ssh:file " ^ command
   ^ " >/dev/null 2>&1")
  = 0

let ensure_git_checkout declaring_toml dep =
  match dep.dep_git_url with
  | None -> Ok ()
  | Some url -> (
      let root = dep.dep_root in
      let clone_step =
        if Sys.file_exists (Filename.concat root ".git") then Ok ()
        else if Sys.file_exists root then
          Error
            [
              lock_error declaring_toml
                ("git cache path `" ^ root ^ "` for dependency `" ^ dep.dep_name
               ^ "` exists but is not a git checkout");
            ]
        else (
          mkdir_p (Filename.dirname root);
          if
            run_git_quiet
              ("git clone --quiet -- " ^ git_quote url ^ " " ^ git_quote root)
          then Ok ()
          else
            Error
              [
                lock_error declaring_toml
                  ("failed to clone git dependency `" ^ dep.dep_name
                 ^ "` from `" ^ url ^ "`");
              ])
      in
      match clone_step with
      | Error _ as failure -> failure
      | Ok () -> (
          (* Refresh remote refs when possible (best-effort: an
             offline sha-pinned checkout still works from cache),
             then fast-forward branch revs to their remote tip so
             `pion update` repins them. Full-sha and tag revs are
             immutable and need no reset. *)
          ignore
            (run_git_quiet
               ("git -C " ^ git_quote root ^ " fetch --quiet origin"));
          let is_full_sha rev =
            String.length rev = 40
            &&
            let rec loop index =
              index >= 40
              ||
              let c = rev.[index] in
              ((c >= '0' && c <= '9')
              || (c >= 'a' && c <= 'f')
              || (c >= 'A' && c <= 'F'))
              && loop (index + 1)
            in
            loop 0
          in
          let fast_forward rev =
            if is_full_sha rev then ()
            else
              ignore
                (run_git_quiet
                   ("git -C " ^ git_quote root ^ " reset --hard --quiet origin/"
                  ^ git_quote rev))
          in
          match dep.dep_git_rev with
          | None ->
              ignore
                (run_git_quiet
                   ("git -C " ^ git_quote root
                  ^ " reset --hard --quiet origin/HEAD"));
              Ok ()
          | Some rev ->
              if
                run_git_quiet
                  ("git -C " ^ git_quote root ^ " checkout --quiet "
                 ^ git_quote rev)
              then (
                fast_forward rev;
                Ok ())
              else
                Error
                  [
                    lock_error declaring_toml
                      ("cannot checkout rev `" ^ rev ^ "` for git dependency `"
                     ^ dep.dep_name ^ "`");
                  ]))

let git_resolved_rev dep =
  match dep.dep_git_url with
  | None -> ""
  | Some _ ->
      let root = dep.dep_root in
      let tmp = Filename.temp_file "pia-pion-rev" ".txt" in
      let ok =
        Sys.command
          ("git -C " ^ git_quote root ^ " rev-parse HEAD > " ^ git_quote tmp
         ^ " 2>/dev/null")
        = 0
      in
      let resolved =
        if ok then
          match read_file tmp with
          | Ok contents -> String.trim contents
          | Error _ -> ""
        else ""
      in
      (try Sys.remove tmp with Sys_error _ -> ());
      if resolved = "" then Option.value ~default:"" dep.dep_git_rev
      else resolved

(* Resolution walks the full dependency graph: the locking project,
   then each path dependency's own pia.toml, recursively. Two
   different roots claiming the same package name, a registry
   (non-path) dependency anywhere in the graph, or a cycle that
   revisits a root with a different name binding are lock errors.
   Returns entries paired with their resolved root, sorted by name. *)
let collect_resolved project =
  let errors = ref [] in
  let by_name : (string, string * lock_entry) Hashtbl.t = Hashtbl.create 16 in
  let registry_reqs : (string, string * string list) Hashtbl.t =
    Hashtbl.create 16
  in
  let visited_roots : (string, unit) Hashtbl.t = Hashtbl.create 16 in
  let top_abs = normalize_absolute project.project_root in
  let rec visit ~declaring_toml ~dependencies depth =
    if depth > 32 then
      errors :=
        lock_error declaring_toml
          "dependency graph is deeper than 32 levels (cycle?)"
        :: !errors
    else
      List.iter
        (fun dep ->
          let entry_opt =
            match (dep.dep_path_text, dep.dep_git_url, dep.dep_registry) with
            | None, None, Some registry_text -> (
                let req = Option.value ~default:"*" dep.dep_version_req in
                let reqs =
                  let previous = Hashtbl.find_opt registry_reqs dep.dep_name in
                  let all =
                    req
                    ::
                    (match previous with
                    | Some (_, existing) -> existing
                    | None -> [])
                  in
                  Hashtbl.replace registry_reqs dep.dep_name (registry_text, all);
                  all
                in
                let declaring_root = Filename.dirname declaring_toml in
                let combined =
                  resolve_registry_dep_multi declaring_root dep.dep_name
                    registry_text reqs
                in
                match combined with
                | Some (version, dir) ->
                    let dep' = { dep with dep_root = dir } in
                    let root_key = normalize_absolute dir in
                    Some
                      ( {
                          entry_name = dep.dep_name;
                          entry_version = dependency_version dep';
                          entry_path_text =
                            relative_from ~from_abs:top_abs ~to_abs:root_key;
                          entry_source_kind = "registry";
                          entry_git_url = "";
                          entry_git_rev = version;
                          entry_registry = registry_text;
                          entry_checksum = tree_checksum dir;
                          entry_contract_checksum = contract_tree_checksum dir;
                        },
                        dir )
                | None ->
                    if dep.dep_root = "" then (
                      errors :=
                        lock_error declaring_toml
                          ("no version of `" ^ dep.dep_name
                         ^ "` satisfies all of [" ^ String.concat "; " reqs
                         ^ "] in registry `" ^ registry_text ^ "`")
                        :: !errors;
                      None)
                    else
                      let root_key = normalize_absolute dep.dep_root in
                      Some
                        ( {
                            entry_name = dep.dep_name;
                            entry_version = dependency_version dep;
                            entry_path_text =
                              relative_from ~from_abs:top_abs ~to_abs:root_key;
                            entry_source_kind = "registry";
                            entry_git_url = "";
                            entry_git_rev =
                              (let base = Filename.basename dep.dep_root in
                               if parse_version base <> None then base
                               else dependency_version dep);
                            entry_registry = registry_text;
                            entry_checksum = tree_checksum dep.dep_root;
                            entry_contract_checksum =
                              contract_tree_checksum dep.dep_root;
                          },
                          dep.dep_root ))
            | None, None, None ->
                errors :=
                  lock_error declaring_toml
                    ("dependency `" ^ dep.dep_name
                   ^ "` has no source (path, git or registry)")
                  :: !errors;
                None
            | _, Some git_url, _ -> (
                match ensure_git_checkout declaring_toml dep with
                | Error diagnostics ->
                    errors := diagnostics @ !errors;
                    None
                | Ok () ->
                    let root_key = normalize_absolute dep.dep_root in
                    Some
                      ( {
                          entry_name = dep.dep_name;
                          entry_version = dependency_version dep;
                          entry_path_text =
                            relative_from ~from_abs:top_abs ~to_abs:root_key;
                          entry_source_kind = "git";
                          entry_git_url = git_url;
                          entry_git_rev = git_resolved_rev dep;
                          entry_registry = "";
                          entry_checksum = tree_checksum dep.dep_root;
                          entry_contract_checksum =
                            contract_tree_checksum dep.dep_root;
                        },
                        dep.dep_root ))
            | Some _, None, _ ->
                let root_key = normalize_absolute dep.dep_root in
                Some
                  ( {
                      entry_name = dep.dep_name;
                      entry_version = dependency_version dep;
                      entry_path_text =
                        relative_from ~from_abs:top_abs ~to_abs:root_key;
                      entry_source_kind = "path";
                      entry_git_url = "";
                      entry_git_rev = "";
                      entry_registry = "";
                      entry_checksum = tree_checksum dep.dep_root;
                      entry_contract_checksum =
                        contract_tree_checksum dep.dep_root;
                    },
                    dep.dep_root )
          in
          match entry_opt with
          | None -> ()
          | Some (entry, source_root) ->
              let root = source_root in
              let root_key = normalize_absolute root in
              (* Vendor-preferred resolution: when the vendored tree
                 under .pion/vendor/<name> hashes exactly to the
                 locked checksums, modules load from the vendor copy
                 (offline, auditable); the manifest graph still
                 walks the original dependency root, and lock
                 entries keep the original path (lock stability). *)
              let effective_key =
                let vendor =
                  Filename.concat
                    (Filename.concat top_abs ".pion/vendor")
                    dep.dep_name
                in
                if
                  (try Sys.is_directory vendor with Sys_error _ -> false)
                  && tree_checksum vendor = entry.entry_checksum
                  && contract_tree_checksum vendor
                     = entry.entry_contract_checksum
                then normalize_absolute vendor
                else root_key
              in
              (match Hashtbl.find_opt by_name dep.dep_name with
              | Some (existing_key, existing_entry)
                when existing_key <> effective_key
                     && existing_entry.entry_source_kind = "registry"
                     && entry.entry_source_kind = "registry"
                     && existing_entry.entry_registry = entry.entry_registry ->
                  (* Bounded solver retry: the later requirement
                     re-resolved the combined constraint set, so
                     the combined entry (satisfying every
                     requirement seen for this name) replaces the
                     earlier single-requirement one. Transitive
                     entries from the superseded version's manifest
                     may linger in the table (documented v1 bound). *)
                  Hashtbl.replace by_name dep.dep_name (effective_key, entry)
              | Some (existing_key, _) when existing_key <> effective_key ->
                  errors :=
                    lock_error declaring_toml
                      ("dependency `" ^ dep.dep_name
                     ^ "` resolves to two different roots (`" ^ existing_key
                     ^ "` and `" ^ effective_key
                     ^ "`); pin one of them in pia.toml")
                    :: !errors
              | Some _ -> ()
              | None ->
                  Hashtbl.replace by_name dep.dep_name (effective_key, entry));
              if not (Hashtbl.mem visited_roots root_key) then (
                Hashtbl.replace visited_roots root_key ();
                match load_project_at root with
                | Ok subproject ->
                    visit ~declaring_toml:subproject.toml_path
                      ~dependencies:subproject.dependencies (depth + 1)
                | Error _ -> ()))
        dependencies
  in
  visit ~declaring_toml:project.toml_path ~dependencies:project.dependencies 0;
  List.iter
    (fun member ->
      let member_root = resolve_relative project.project_root member in
      match load_project_at member_root with
      | Ok member_project ->
          visit ~declaring_toml:member_project.toml_path
            ~dependencies:member_project.dependencies 1
      | Error diagnostics -> errors := diagnostics @ !errors)
    project.workspace_members;
  match !errors with
  | [] ->
      let resolved =
        Hashtbl.fold
          (fun _ (root_key, entry) accumulated ->
            (entry, root_key) :: accumulated)
          by_name []
      in
      Ok
        (List.sort
           (fun (left, _) (right, _) ->
             compare left.entry_name right.entry_name)
           resolved)
  | _ -> Error (List.rev !errors)

let compute_lock project =
  match collect_resolved project with
  | Ok resolved -> List.map fst resolved
  | Error _ -> []

let write_lock project =
  match collect_resolved project with
  | Error diagnostics -> Error diagnostics
  | Ok resolved -> (
      let lock = { lock_dependencies = List.map fst resolved } in
      try
        let channel = open_out_bin project.lock_path in
        Fun.protect
          ~finally:(fun () -> close_out_noerr channel)
          (fun () -> output_string channel (render_lock lock));
        Ok ()
      with Sys_error message ->
        Error
          [
            Diagnostic.error ~code:"E_IO" ~message
              ~span:(Span.empty ~file:project.lock_path)
              ();
          ])

(* ---- lockfile signing (Ed25519 over pia.lock bytes) --------------------- *)

let hex_encode_bytes bytes =
  let output = Buffer.create (String.length bytes * 2) in
  String.iter
    (fun byte ->
      Buffer.add_string output (Printf.sprintf "%02x" (Char.code byte)))
    bytes;
  Buffer.contents output

let decode_hex_bytes text =
  let length = String.length text in
  if length mod 2 <> 0 then None
  else
    let digit c =
      match c with
      | '0' .. '9' -> Some (Char.code c - 48)
      | 'a' .. 'f' -> Some (Char.code c - 87)
      | 'A' .. 'F' -> Some (Char.code c - 55)
      | _ -> None
    in
    let rec loop index acc =
      if index >= length then Some (List.rev acc)
      else
        match (digit text.[index], digit text.[index + 1]) with
        | Some hi, Some lo -> loop (index + 2) (Char.chr ((hi * 16) + lo) :: acc)
        | _ -> None
    in
    match loop 0 [] with
    | Some bytes ->
        let result = Bytes.create (List.length bytes) in
        List.iteri (fun index byte -> Bytes.set result index byte) bytes;
        Some (Bytes.to_string result)
    | None -> None

let read_seed_bytes path =
  match read_file path with
  | Error message ->
      Error
        [
          Diagnostic.error ~code:"E_LOCK" ~message ~span:(Span.empty ~file:path)
            ();
        ]
  | Ok contents -> (
      let tokens =
        List.filter
          (fun token -> token <> "")
          (String.split_on_char ' '
             (String.map
                (fun c -> if c = '\n' || c = '\t' || c = '\r' then ' ' else c)
                contents))
      in
      let hex =
        match tokens with
        | [ _label; hex ] -> Some hex
        | [ hex ] -> Some hex
        | _ -> None
      in
      match hex with
      | Some hex -> (
          match decode_hex_bytes hex with
          | Some seed when String.length seed = 32 -> Ok seed
          | _ ->
              Error
                [
                  lock_error path
                    "signing key file must contain a 32-byte hex seed";
                ])
      | None ->
          Error
            [
              lock_error path "signing key file must contain a 32-byte hex seed";
            ])

let lock_signature_path project = project.lock_path ^ ".sig"

let sign_lock project seed_path =
  match read_seed_bytes seed_path with
  | Error _ as failure -> failure
  | Ok seed -> (
      match read_file project.lock_path with
      | Error message ->
          Error
            [
              Diagnostic.error ~code:"E_IO" ~message
                ~span:(Span.empty ~file:project.lock_path)
                ();
            ]
      | Ok lock_bytes -> (
          let public = Ed25519.public_key_of_seed seed in
          let key_id = String.sub (Sha256.sha256_hex public) 0 16 in
          let signature = hex_encode_bytes (Ed25519.sign seed lock_bytes) in
          let rendered =
            Json.render
              (Json.Obj
                 [
                   ("algorithm", Json.Str "ed25519");
                   ("key_id", Json.Str key_id);
                   ("signature", Json.Str signature);
                 ])
            ^ "\n"
          in
          try
            let channel = open_out_bin (lock_signature_path project) in
            Fun.protect
              ~finally:(fun () -> close_out_noerr channel)
              (fun () -> output_string channel rendered);
            Ok ()
          with Sys_error message ->
            Error
              [
                Diagnostic.error ~code:"E_IO" ~message
                  ~span:(Span.empty ~file:(lock_signature_path project))
                  ();
              ]))

let lock_signature_diagnostic project =
  let sig_path = lock_signature_path project in
  let trusted =
    match Sys.getenv_opt "PIA_PION_TRUSTED_KEY" with
    | Some value when String.trim value <> "" -> Some value
    | _ -> None
  in
  let has_sig = Sys.file_exists sig_path in
  match (has_sig, trusted) with
  | false, None -> None
  | false, Some _ ->
      Some
        (lock_error sig_path
           "trusted key configured (PIA_PION_TRUSTED_KEY) but \
            pia.lock.sig             is missing; run `pia pion sign`")
  | true, None ->
      Some
        (lock_error sig_path
           "pia.lock.sig present but no trusted key configured             \
            (PIA_PION_TRUSTED_KEY)")
  | true, Some trusted_hex -> (
      let trusted_hex = String.trim trusted_hex in
      match decode_hex_bytes trusted_hex with
      | Some public when String.length public = 32 -> (
          match (read_file sig_path, read_file project.lock_path) with
          | Ok sig_contents, Ok lock_bytes -> (
              try
                let parsed = Json.parse sig_contents in
                let field key =
                  match Json.get key parsed with
                  | Some (Json.Str value) -> Some value
                  | _ -> None
                in
                let expected_key_id =
                  String.sub (Sha256.sha256_hex public) 0 16
                in
                match
                  (field "algorithm", field "key_id", field "signature")
                with
                | Some "ed25519", Some key_id, Some signature_hex
                  when key_id = expected_key_id -> (
                    match decode_hex_bytes signature_hex with
                    | Some signature ->
                        if Ed25519.verify public lock_bytes signature then None
                        else
                          Some
                            (lock_error sig_path
                               "invalid Ed25519 signature on pia.lock")
                    | None ->
                        Some
                          (lock_error sig_path
                             "invalid signature encoding in pia.lock.sig"))
                | _ ->
                    Some
                      (lock_error sig_path
                         "pia.lock.sig key_id does not match trusted key")
              with Json.Parse_error message ->
                Some (lock_error sig_path ("invalid pia.lock.sig: " ^ message)))
          | _ ->
              Some (lock_error sig_path "cannot read pia.lock or pia.lock.sig"))
      | _ ->
          Some
            (lock_error sig_path
               "PIA_PION_TRUSTED_KEY must be a 32-byte hex public key"))

let verify_project project =
  if not (Sys.file_exists project.lock_path) then
    Error
      [
        lock_error project.lock_path
          ("missing pia.lock for project `" ^ project.package_name
         ^ "`; run `pia pion lock` first");
      ]
  else
    match read_lock project.lock_path with
    | Error _ as failure -> failure
    | Ok lock -> (
        match collect_resolved project with
        | Error diagnostics -> Error diagnostics
        | Ok resolved -> (
            let expected = List.map fst resolved in
            let by_name entries name =
              List.find_opt (fun entry -> entry.entry_name = name) entries
            in
            let errors = ref [] in
            let add message =
              errors := lock_error project.lock_path message :: !errors
            in
            let check_entry expected_entry =
              match
                by_name lock.lock_dependencies expected_entry.entry_name
              with
              | None ->
                  add
                    ("pia.lock has no entry for dependency `"
                   ^ expected_entry.entry_name ^ "`; run `pia pion lock`")
              | Some entry ->
                  if entry.entry_version <> expected_entry.entry_version then
                    add
                      ("pia.lock entry for `" ^ expected_entry.entry_name
                     ^ "` has version `" ^ entry.entry_version ^ "`, expected `"
                     ^ expected_entry.entry_version ^ "`");
                  if
                    entry.entry_path_text <> expected_entry.entry_path_text
                    && not
                         (entry.entry_checksum = expected_entry.entry_checksum
                         && entry.entry_contract_checksum
                            = expected_entry.entry_contract_checksum)
                  then
                    add
                      ("pia.lock entry for `" ^ expected_entry.entry_name
                     ^ "` has path `" ^ entry.entry_path_text ^ "`, expected `"
                     ^ expected_entry.entry_path_text ^ "`");
                  if entry.entry_source_kind <> expected_entry.entry_source_kind
                  then
                    add
                      ("pia.lock entry for `" ^ expected_entry.entry_name
                     ^ "` has source kind `" ^ entry.entry_source_kind
                     ^ "`, expected `" ^ expected_entry.entry_source_kind ^ "`"
                      );
                  if entry.entry_git_url <> expected_entry.entry_git_url then
                    add
                      ("pia.lock entry for `" ^ expected_entry.entry_name
                     ^ "` has git url `" ^ entry.entry_git_url ^ "`, expected `"
                     ^ expected_entry.entry_git_url ^ "`");
                  if entry.entry_git_rev <> expected_entry.entry_git_rev then
                    add
                      ("pia.lock entry for `" ^ expected_entry.entry_name
                     ^ "` has source rev `" ^ entry.entry_git_rev
                     ^ "`, expected `" ^ expected_entry.entry_git_rev
                     ^ "`; run `pia pion update`");
                  if entry.entry_registry <> expected_entry.entry_registry then
                    add
                      ("pia.lock entry for `" ^ expected_entry.entry_name
                     ^ "` has registry `" ^ entry.entry_registry
                     ^ "`, expected `" ^ expected_entry.entry_registry ^ "`");
                  if entry.entry_checksum <> expected_entry.entry_checksum then
                    add
                      ("checksum mismatch for dependency `"
                     ^ expected_entry.entry_name ^ "`: lock has `"
                     ^ entry.entry_checksum ^ "`, tree hashes to `"
                     ^ expected_entry.entry_checksum ^ "`");
                  if
                    entry.entry_contract_checksum
                    <> expected_entry.entry_contract_checksum
                  then
                    add
                      ("contract checksum mismatch for dependency `"
                     ^ expected_entry.entry_name ^ "`: lock has `"
                     ^ entry.entry_contract_checksum ^ "`, tree hashes to `"
                     ^ expected_entry.entry_contract_checksum ^ "`")
            in
            List.iter check_entry expected;
            List.iter
              (fun entry ->
                if
                  not
                    (List.exists
                       (fun dep -> dep.entry_name = entry.entry_name)
                       expected)
                then
                  add
                    ("pia.lock entry `" ^ entry.entry_name
                   ^ "` is not in the resolved dependency graph; run `pia pion \
                      lock`"))
              lock.lock_dependencies;
            match !errors with
            | [] -> (
                match lock_signature_diagnostic project with
                | None -> Ok ()
                | Some diagnostic -> Error [ diagnostic ])
            | _ -> Error (List.rev !errors)))

let copy_file source dest =
  match read_file source with
  | Error message -> Error message
  | Ok contents -> (
      try
        let channel = open_out_bin dest in
        Fun.protect
          ~finally:(fun () -> close_out_noerr channel)
          (fun () -> output_string channel contents);
        Ok ()
      with Sys_error message -> Error message)

(* `pia pion install`: verify the lock, then materialise the exact
   locked sources (.pia/.piai) under .pion/vendor/<name>/ so the
   vendored tree can be audited offline. Refuses to install when the
   lock disagrees with the trees. Returns the vendor directory. *)
let install_project project =
  match verify_project project with
  | Error _ as failure -> failure
  | Ok () -> (
      match collect_resolved project with
      | Error diagnostics -> Error diagnostics
      | Ok resolved -> (
          let vendor_root =
            Filename.concat project.project_root ".pion/vendor"
          in
          let failures = ref [] in
          List.iter
            (fun (entry, root_abs) ->
              let root =
                if Filename.is_relative root_abs then
                  Filename.concat (Sys.getcwd ()) root_abs
                else root_abs
              in
              let dest_root = Filename.concat vendor_root entry.entry_name in
              mkdir_p dest_root;
              let files =
                let sources =
                  List.rev (collect_tree_files root root "" [])
                  |> List.sort (fun (left, _) (right, _) -> compare left right)
                in
                let manifest =
                  let candidate = Filename.concat root "pia.toml" in
                  if Sys.file_exists candidate then [ ("pia.toml", candidate) ]
                  else []
                in
                sources @ manifest
              in
              List.iter
                (fun (relative, source) ->
                  let dest = Filename.concat dest_root relative in
                  mkdir_p (Filename.dirname dest);
                  match copy_file source dest with
                  | Ok () -> ()
                  | Error message ->
                      failures :=
                        Diagnostic.error ~code:"E_IO"
                          ~message:
                            ("cannot vendor `" ^ entry.entry_name ^ "` file `"
                           ^ relative ^ "`: " ^ message)
                          ~span:(Span.empty ~file:project.lock_path)
                          ()
                        :: !failures)
                files)
            resolved;
          match !failures with
          | [] -> Ok vendor_root
          | _ -> Error (List.rev !failures)))

let init_project directory =
  let toml_path = Filename.concat directory "pia.toml" in
  if Sys.file_exists toml_path then
    Error
      [
        lock_error toml_path ("pia.toml already exists in `" ^ directory ^ "`");
      ]
  else
    let name =
      let rec trim_slash value =
        if String.length value > 1 && String.ends_with ~suffix:"/" value then
          trim_slash (String.sub value 0 (String.length value - 1))
        else value
      in
      Filename.basename (trim_slash directory)
    in
    let contents =
      "[package]\nname = \"" ^ name
      ^ "\"\n\
         version = \"0.0.1\"\n\n\
         [dependencies]\n\n\
         [policy]\n\
         strict = true\n\
         require_trusted_imports = false\n"
    in
    try
      let channel = open_out_bin toml_path in
      Fun.protect
        ~finally:(fun () -> close_out_noerr channel)
        (fun () -> output_string channel contents);
      Ok ()
    with Sys_error message ->
      Error
        [
          Diagnostic.error ~code:"E_IO" ~message
            ~span:(Span.empty ~file:toml_path)
            ();
        ]

(* ---- manifest editing: pion add/remove/update (path deps) ---- *)

let toml_escape value =
  let buffer = Buffer.create (String.length value + 8) in
  String.iter
    (fun c ->
      match c with
      | '"' -> Buffer.add_string buffer "\\\""
      | '\\' -> Buffer.add_string buffer "\\\\"
      | '\n' -> Buffer.add_string buffer "\\n"
      | '\r' -> Buffer.add_string buffer "\\r"
      | '\t' -> Buffer.add_string buffer "\\t"
      | c -> Buffer.add_char buffer c)
    value;
  Buffer.contents buffer

let write_text_file path contents =
  try
    let channel = open_out_bin path in
    Fun.protect
      ~finally:(fun () -> close_out_noerr channel)
      (fun () -> output_string channel contents);
    Ok ()
  with Sys_error message ->
    Error
      [
        Diagnostic.error ~code:"E_IO" ~message ~span:(Span.empty ~file:path) ();
      ]

(* valid_dependency_name moved to the top of the file. *)

let section_header_of_line line =
  let trimmed = String.trim (strip_comment line) in
  let length = String.length trimmed in
  if length >= 2 && trimmed.[0] = '[' && trimmed.[length - 1] = ']' then
    Some (String.trim (String.sub trimmed 1 (length - 2)))
  else None

let find_section lines wanted =
  let headers =
    List.filter_map
      (fun (index, line) ->
        match section_header_of_line line with
        | Some name when name = wanted -> Some index
        | _ -> None)
      (List.mapi (fun index line -> (index, line)) lines)
  in
  match headers with
  | [] -> None
  | header_index :: _ ->
      let next_index =
        let rec scan index =
          if index >= List.length lines then List.length lines
          else
            match section_header_of_line (List.nth lines index) with
            | Some _ when index > header_index -> index
            | _ -> scan (index + 1)
        in
        scan (header_index + 1)
      in
      Some (header_index, next_index)

let dependency_line_in lines header_index next_index name =
  let is_dependency_line line =
    let trimmed = String.trim (strip_comment line) in
    let name_length = String.length name in
    String.length trimmed > name_length
    && String.sub trimmed 0 name_length = name
    &&
    let following = trimmed.[name_length] in
    following = ' ' || following = '\t' || following = '='
  in
  let rec scan index =
    if index >= next_index then None
    else if is_dependency_line (List.nth lines index) then Some index
    else scan (index + 1)
  in
  scan (header_index + 1)

let remove_lines lines ~first ~count =
  List.filteri (fun index _ -> index < first || index >= first + count) lines

let join_lines lines =
  String.concat "\n" lines ^ if lines = [] then "" else "\n"

let take_lines lines count = List.filteri (fun index _ -> index < count) lines
let drop_lines lines count = List.filteri (fun index _ -> index >= count) lines

let add_dependency root name path_text =
  if not (valid_dependency_name name) then
    Error
      [
        lock_error
          (Filename.concat root "pia.toml")
          ("invalid dependency name `" ^ name ^ "`");
      ]
  else
    match load_project_at root with
    | Error diagnostics -> Error diagnostics
    | Ok project -> (
        if List.exists (fun dep -> dep.dep_name = name) project.dependencies
        then
          Error
            [
              lock_error project.toml_path
                ("dependency `" ^ name ^ "` already exists in pia.toml");
            ]
        else if not (Sys.file_exists (resolve_relative root path_text)) then
          Error
            [
              lock_error project.toml_path
                ("dependency path `" ^ path_text ^ "` does not exist");
            ]
        else if
          not
            (Sys.file_exists
               (Filename.concat
                  (resolve_relative root path_text)
                  (name ^ ".pia"))
            || Sys.file_exists
                 (Filename.concat (resolve_relative root path_text) name))
        then
          Error
            [
              lock_error project.toml_path
                ("dependency path `" ^ path_text ^ "` does not contain module `"
               ^ name ^ "` (expected `" ^ name ^ ".pia` at the dependency root)"
                );
            ]
        else
          match read_file project.toml_path with
          | Error message ->
              Error
                [
                  Diagnostic.error ~code:"E_IO" ~message
                    ~span:(Span.empty ~file:project.toml_path)
                    ();
                ]
          | Ok contents -> (
              let lines = String.split_on_char '\n' contents in
              (* A trailing newline yields a final empty line; drop
                 it so insertions land at real line boundaries. *)
              let lines =
                match List.rev lines with
                | "" :: rest -> List.rev rest
                | _ -> lines
              in
              let entry =
                name ^ " = { path = \"" ^ toml_escape path_text ^ "\" }"
              in
              let new_lines =
                match find_section lines "dependencies" with
                | None -> lines @ [ ""; "[dependencies]"; entry ]
                | Some (header_index, _) ->
                    let before, after =
                      ( take_lines lines (header_index + 1),
                        drop_lines lines (header_index + 1) )
                    in
                    before @ [ entry ] @ after
              in
              match
                write_text_file project.toml_path (join_lines new_lines)
              with
              | Error _ as failure -> failure
              | Ok () -> (
                  match load_project_at root with
                  | Error diagnostics -> Error diagnostics
                  | Ok project -> write_lock project)))

(* valid_git_url / valid_git_rev moved to the top of the file. *)

let add_git_dependency root name url rev_opt =
  if not (valid_dependency_name name) then
    Error
      [
        lock_error
          (Filename.concat root "pia.toml")
          ("invalid dependency name `" ^ name ^ "`");
      ]
  else if not (valid_git_url url) then
    Error
      [
        lock_error
          (Filename.concat root "pia.toml")
          ("invalid git url `" ^ url ^ "`");
      ]
  else
    match rev_opt with
    | Some rev when not (valid_git_rev rev) ->
        Error
          [
            lock_error
              (Filename.concat root "pia.toml")
              ("invalid git rev `" ^ rev ^ "`");
          ]
    | _ -> (
        match load_project_at root with
        | Error diagnostics -> Error diagnostics
        | Ok project -> (
            if List.exists (fun dep -> dep.dep_name = name) project.dependencies
            then
              Error
                [
                  lock_error project.toml_path
                    ("dependency `" ^ name ^ "` already exists in pia.toml");
                ]
            else
              let dep =
                {
                  dep_name = name;
                  dep_path_text = None;
                  dep_git_url = Some url;
                  dep_git_rev = rev_opt;
                  dep_registry = None;
                  dep_version_req = None;
                  dep_root = git_cache_root name rev_opt;
                }
              in
              match ensure_git_checkout project.toml_path dep with
              | Error diagnostics -> Error diagnostics
              | Ok () -> (
                  if
                    not
                      (Sys.file_exists
                         (Filename.concat dep.dep_root (name ^ ".pia"))
                      || Sys.file_exists (Filename.concat dep.dep_root name))
                  then
                    Error
                      [
                        lock_error project.toml_path
                          ("git dependency `" ^ name ^ "` from `" ^ url
                         ^ "` does not contain module `" ^ name
                         ^ "` (expected `" ^ name
                         ^ ".pia` at the repository root)");
                      ]
                  else
                    match read_file project.toml_path with
                    | Error message ->
                        Error
                          [
                            Diagnostic.error ~code:"E_IO" ~message
                              ~span:(Span.empty ~file:project.toml_path)
                              ();
                          ]
                    | Ok contents -> (
                        let lines = String.split_on_char '\n' contents in
                        let lines =
                          match List.rev lines with
                          | "" :: rest -> List.rev rest
                          | _ -> lines
                        in
                        let entry =
                          name ^ " = { git = \"" ^ toml_escape url ^ "\""
                          ^ (match rev_opt with
                            | Some rev -> ", rev = \"" ^ toml_escape rev ^ "\""
                            | None -> "")
                          ^ " }"
                        in
                        let new_lines =
                          match find_section lines "dependencies" with
                          | None -> lines @ [ ""; "[dependencies]"; entry ]
                          | Some (header_index, _) ->
                              let before, after =
                                ( take_lines lines (header_index + 1),
                                  drop_lines lines (header_index + 1) )
                              in
                              before @ [ entry ] @ after
                        in
                        match
                          write_text_file project.toml_path
                            (join_lines new_lines)
                        with
                        | Error _ as failure -> failure
                        | Ok () -> (
                            match load_project_at root with
                            | Error diagnostics -> Error diagnostics
                            | Ok project -> write_lock project)))))

let add_registry_dependency root name req registry_text =
  if not (valid_dependency_name name) then
    Error
      [
        lock_error
          (Filename.concat root "pia.toml")
          ("invalid dependency name `" ^ name ^ "`");
      ]
  else if not (valid_version_req req) then
    Error
      [
        lock_error
          (Filename.concat root "pia.toml")
          ("invalid version requirement `" ^ req ^ "`");
      ]
  else
    match load_project_at root with
    | Error diagnostics -> Error diagnostics
    | Ok project -> (
        if List.exists (fun dep -> dep.dep_name = name) project.dependencies
        then
          Error
            [
              lock_error project.toml_path
                ("dependency `" ^ name ^ "` already exists in pia.toml");
            ]
        else
          match resolve_registry_dep root name registry_text (Some req) with
          | None ->
              Error
                [
                  lock_error project.toml_path
                    ("no version of `" ^ name ^ "` satisfies `" ^ req
                   ^ "` in registry `" ^ registry_text ^ "`");
                ]
          | Some (_version, dir) -> (
              if
                not
                  (Sys.file_exists (Filename.concat dir (name ^ ".pia"))
                  || Sys.file_exists (Filename.concat dir name))
              then
                Error
                  [
                    lock_error project.toml_path
                      ("registry dependency `" ^ name ^ "` at `" ^ dir
                     ^ "` does not contain module `" ^ name ^ "`");
                  ]
              else
                match read_file project.toml_path with
                | Error message ->
                    Error
                      [
                        Diagnostic.error ~code:"E_IO" ~message
                          ~span:(Span.empty ~file:project.toml_path)
                          ();
                      ]
                | Ok contents -> (
                    let lines = String.split_on_char '\n' contents in
                    let lines =
                      match List.rev lines with
                      | "" :: rest -> List.rev rest
                      | _ -> lines
                    in
                    let entry =
                      name ^ " = { version = \"" ^ toml_escape req
                      ^ "\", registry = \"" ^ toml_escape registry_text ^ "\" }"
                    in
                    let new_lines =
                      match find_section lines "dependencies" with
                      | None -> lines @ [ ""; "[dependencies]"; entry ]
                      | Some (header_index, _) ->
                          let before, after =
                            ( take_lines lines (header_index + 1),
                              drop_lines lines (header_index + 1) )
                          in
                          before @ [ entry ] @ after
                    in
                    match
                      write_text_file project.toml_path (join_lines new_lines)
                    with
                    | Error _ as failure -> failure
                    | Ok () -> (
                        match load_project_at root with
                        | Error diagnostics -> Error diagnostics
                        | Ok project -> write_lock project))))

let remove_dependency root name =
  match load_project_at root with
  | Error diagnostics -> Error diagnostics
  | Ok project -> (
      if not (List.exists (fun dep -> dep.dep_name = name) project.dependencies)
      then
        Error
          [
            lock_error project.toml_path
              ("dependency `" ^ name ^ "` is not in pia.toml");
          ]
      else
        match read_file project.toml_path with
        | Error message ->
            Error
              [
                Diagnostic.error ~code:"E_IO" ~message
                  ~span:(Span.empty ~file:project.toml_path)
                  ();
              ]
        | Ok contents -> (
            let lines = String.split_on_char '\n' contents in
            let lines =
              match List.rev lines with
              | "" :: rest -> List.rev rest
              | _ -> lines
            in
            let lines =
              match find_section lines "dependencies" with
              | None -> lines
              | Some (header_index, next_index) -> (
                  match
                    dependency_line_in lines header_index next_index name
                  with
                  | None -> lines
                  | Some index -> remove_lines lines ~first:index ~count:1)
            in
            let lines =
              match find_section lines ("permissions." ^ name) with
              | None -> lines
              | Some (header_index, next_index) ->
                  remove_lines lines ~first:header_index
                    ~count:(next_index - header_index)
            in
            match write_text_file project.toml_path (join_lines lines) with
            | Error _ as failure -> failure
            | Ok () -> (
                match load_project_at root with
                | Error diagnostics -> Error diagnostics
                | Ok project -> write_lock project)))

let update_dependencies root name_opt =
  match load_project_at root with
  | Error diagnostics -> Error diagnostics
  | Ok project -> (
      match name_opt with
      | Some name
        when not
               (List.exists
                  (fun dep -> dep.dep_name = name)
                  project.dependencies) ->
          Error
            [
              lock_error project.toml_path
                ("dependency `" ^ name ^ "` is not in pia.toml");
            ]
      | _ -> write_lock project)
