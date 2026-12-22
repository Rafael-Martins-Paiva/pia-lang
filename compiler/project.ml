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
  dependencies : dependency list;
  grants : (string * grant list) list;
  strict : bool;
}

type lock_entry = {
  entry_name : string;
  entry_version : string;
  entry_path_text : string;
  entry_source_kind : string;
  entry_git_url : string;
  entry_git_rev : string;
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
          | Some _ -> (
              skip_ws ();
              let start = !index in
              while
                !index < length && text.[!index] <> '=' && text.[!index] <> ','
              do
                incr index
              done;
              let key =
                String.trim (String.sub text start (!index - start))
              in
              if peek () <> Some '=' then fail_at "expected `=` in table"
              else (
                incr index;
                match parse_value () with
                | Error _ as failure -> failure
                | Ok value ->
                    skip_ws ();
                    (match peek () with
                    | Some ',' ->
                        incr index;
                        fields ((key, value) :: acc)
                    | Some '}' ->
                        incr index;
                        Ok (Toml_table ((key, value) :: acc))
                    | _ -> fail_at "expected `,` or `}` in table")))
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
              | Ok value ->
                  skip_ws ();
                  (match peek () with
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
  let sections :
      (string list * (string * toml_value) list ref) list ref =
    ref []
  in
  let current :
      (string list * (string * toml_value) list ref) option ref =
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
      else if String.starts_with ~prefix:"[" line then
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
          else (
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
        | Some eq_index ->
            let key = String.sub line 0 eq_index |> String.trim in
            let value_text =
              String.sub line (eq_index + 1)
                (String.length line - eq_index - 1)
            in
            (match parse_toml_value value_text with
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
  match List.find_opt (fun (components, _) -> components = [ name ]) sections with
  | Some (_, fields) -> fields
  | None -> []

let string_field fields key =
  match List.assoc_opt key fields with
  | Some (Toml_string value) -> Some value
  | Some (Toml_raw value) -> Some value
  | _ -> None

let resolve_relative root path =
  if Filename.is_relative path then Filename.concat root path else path

(* Git dependencies are cloned into a content-addressed-by-rev
   cache (PIA_PION_CACHE, else XDG_CACHE_HOME/pion, else
   ~/.cache/pion). The checkout directory is keyed by the
   declared rev text (sanitised); the lock pins the resolved
   commit sha, so a moved branch changes the lock on update. *)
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

let sanitize_rev rev =
  let buffer = Buffer.create (String.length rev) in
  String.iter
    (fun c ->
      if
        (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
        || (c >= '0' && c <= '9') || c = '.' || c = '_' || c = '-'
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

let load_project_at root =
  let toml_path = Filename.concat root "pia.toml" in
  match read_file toml_path with
  | Error message ->
      Error
        [
          Diagnostic.error ~code:"E_IO" ~message
            ~span:(Span.empty ~file:toml_path) ();
        ]
  | Ok contents -> (
      match parse_toml toml_path contents with
      | Error _ as failure -> failure
      | Ok sections ->
          let package_fields = section_fields sections "package" in
          let package_name =
            Option.value ~default:""
              (string_field package_fields "name")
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
                            dep_version_req =
                              string_field fields "version";
                            dep_root =
                              resolve_relative root path_text;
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
                                dep_version_req =
                                  string_field fields "version";
                                dep_root =
                                  git_cache_root key git_rev;
                              }
                        | None ->
                            Some
                              {
                                dep_name = key;
                                dep_path_text = None;
                                dep_git_url = None;
                                dep_git_rev = None;
                                dep_version_req =
                                  string_field fields "version";
                                dep_root = "";
                              }))
                | Toml_string version_req ->
                    Some
                      {
                        dep_name = key;
                        dep_path_text = None;
                        dep_git_url = None;
                        dep_git_rev = None;
                        dep_version_req = Some version_req;
                        dep_root = "";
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
                                Some { grant_verb = verb; grant_scopes = scopes }
                            | _ -> None)
                          fields )
                | _ -> None)
              sections
          in
          Ok
            {
              project_root = root;
              toml_path;
              lock_path = Filename.concat root "pia.lock";
              package_name;
              package_version;
              dependencies;
              grants;
              strict =
                (match List.assoc_opt "strict" (section_fields sections "policy") with
                 | Some (Toml_bool true) -> true
                 | _ -> false);
            })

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
    if entry.entry_source_kind = "git" then
      Json.Obj
        [
          ("kind", Json.Str "git");
          ("url", Json.Str entry.entry_git_url);
          ("rev", Json.Str entry.entry_git_rev);
          ("path", Json.Str entry.entry_path_text);
        ]
    else
      Json.Obj
        [
          ("kind", Json.Str "path");
          ("path", Json.Str entry.entry_path_text);
        ]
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
          Diagnostic.error ~code:"E_IO" ~message
            ~span:(Span.empty ~file:path) ();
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
                  let git_url =
                    Option.value ~default:"" (source_field "url")
                  in
                  let git_rev =
                    Option.value ~default:"" (source_field "rev")
                  in
                  match
                    ( field "name",
                      field "version",
                      source_path,
                      field "checksum" )
                  with
                  | Some entry_name, Some entry_version, Some entry_path_text, Some entry_checksum ->
                      Some
                        {
                          entry_name;
                          entry_version;
                          entry_path_text;
                          entry_source_kind = source_kind;
                          entry_git_url = git_url;
                          entry_git_rev = git_rev;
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
    List.filter (fun c -> c <> "" && c <> ".") (String.split_on_char '/' absolute)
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
      (match Filename.dirname dir with parent -> if parent <> dir then loop parent);
      try Sys.mkdir dir 0o755 with Sys_error _ -> ())
  in
  loop path

(* ---- git dependency checkouts ------------------------------------------ *)

let git_quote = Filename.quote

let run_git_quiet command =
  Sys.command (command ^ " >/dev/null 2>&1") = 0

let ensure_git_checkout declaring_toml dep =
  match dep.dep_git_url with
  | None -> Ok ()
  | Some url ->
      let root = dep.dep_root in
      let clone_step =
        if Sys.file_exists (Filename.concat root ".git") then Ok ()
        else if Sys.file_exists root then
          Error
            [
              lock_error declaring_toml
                ("git cache path `" ^ root ^ "` for dependency `"
               ^ dep.dep_name ^ "` exists but is not a git checkout");
            ]
        else (
          mkdir_p (Filename.dirname root);
          if
            run_git_quiet
              ("git clone --quiet " ^ git_quote url ^ " " ^ git_quote root)
          then Ok ()
          else
            Error
              [
                lock_error declaring_toml
                  ("failed to clone git dependency `" ^ dep.dep_name
                 ^ "` from `" ^ url ^ "`");
              ])
      in
      (match clone_step with
       | Error _ as failure -> failure
       | Ok () ->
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
               ((c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')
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
                    ("git -C " ^ git_quote root
                   ^ " reset --hard --quiet origin/" ^ git_quote rev))
           in
           (match dep.dep_git_rev with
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
                        ("cannot checkout rev `" ^ rev
                       ^ "` for git dependency `" ^ dep.dep_name ^ "`");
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
          (match read_file tmp with Ok contents -> String.trim contents | Error _ -> "")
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
            match (dep.dep_path_text, dep.dep_git_url) with
            | None, None ->
                errors :=
                  lock_error declaring_toml
                    ("registry dependency `" ^ dep.dep_name
                   ^ "` is not supported yet (path and git dependencies only)")
                  :: !errors;
                None
            | _, Some git_url ->
                (match ensure_git_checkout declaring_toml dep with
                 | Error diagnostics ->
                     errors := diagnostics @ !errors;
                     None
                 | Ok () ->
                     let root_key = normalize_absolute dep.dep_root in
                     Some
                       {
                         entry_name = dep.dep_name;
                         entry_version = dependency_version dep;
                         entry_path_text =
                           relative_from ~from_abs:top_abs ~to_abs:root_key;
                         entry_source_kind = "git";
                         entry_git_url = git_url;
                         entry_git_rev = git_resolved_rev dep;
                         entry_checksum = tree_checksum dep.dep_root;
                         entry_contract_checksum =
                           contract_tree_checksum dep.dep_root;
                       })
            | Some _, None ->
                let root_key = normalize_absolute dep.dep_root in
                Some
                  {
                    entry_name = dep.dep_name;
                    entry_version = dependency_version dep;
                    entry_path_text =
                      relative_from ~from_abs:top_abs ~to_abs:root_key;
                    entry_source_kind = "path";
                    entry_git_url = "";
                    entry_git_rev = "";
                    entry_checksum = tree_checksum dep.dep_root;
                    entry_contract_checksum =
                      contract_tree_checksum dep.dep_root;
                  }
          in
          match entry_opt with
          | None -> ()
          | Some entry ->
              let root = dep.dep_root in
              let root_key = normalize_absolute root in
              (match Hashtbl.find_opt by_name dep.dep_name with
               | Some (existing_key, _) when existing_key <> root_key ->
                   errors :=
                     lock_error declaring_toml
                       ("dependency `" ^ dep.dep_name
                      ^ "` resolves to two different roots (`"
                      ^ existing_key ^ "` and `" ^ root_key
                      ^ "`); pin one of them in pia.toml")
                     :: !errors
               | Some _ -> ()
               | None -> Hashtbl.replace by_name dep.dep_name (root_key, entry));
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
  match !errors with
  | [] ->
      let resolved =
        Hashtbl.fold
          (fun _ (root_key, entry) accumulated -> (entry, root_key) :: accumulated)
          by_name []
      in
      Ok
        (List.sort
           (fun (left, _) (right, _) -> compare left.entry_name right.entry_name)
           resolved)
  | _ -> Error (List.rev !errors)

let compute_lock project =
  match collect_resolved project with
  | Ok resolved -> List.map fst resolved
  | Error _ -> []

let write_lock project =
  match collect_resolved project with
  | Error diagnostics -> Error diagnostics
  | Ok resolved ->
      let lock = { lock_dependencies = List.map fst resolved } in
      (try
         let channel = open_out_bin project.lock_path in
         Fun.protect
           ~finally:(fun () -> close_out_noerr channel)
           (fun () -> output_string channel (render_lock lock));
         Ok ()
       with Sys_error message ->
         Error
           [
             Diagnostic.error ~code:"E_IO" ~message
               ~span:(Span.empty ~file:project.lock_path) ();
           ])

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
        | Ok resolved ->
            let expected = List.map fst resolved in
            let by_name entries name =
              List.find_opt (fun entry -> entry.entry_name = name) entries
            in
            let errors = ref [] in
            let add message =
              errors := lock_error project.lock_path message :: !errors
            in
            let check_entry expected_entry =
              match by_name lock.lock_dependencies expected_entry.entry_name with
              | None ->
                  add
                    ("pia.lock has no entry for dependency `"
                   ^ expected_entry.entry_name
                   ^ "`; run `pia pion lock`")
              | Some entry ->
                  if entry.entry_version <> expected_entry.entry_version then
                    add
                      ("pia.lock entry for `" ^ expected_entry.entry_name
                     ^ "` has version `" ^ entry.entry_version
                     ^ "`, expected `" ^ expected_entry.entry_version ^ "`");
                  if entry.entry_path_text <> expected_entry.entry_path_text then
                    add
                      ("pia.lock entry for `" ^ expected_entry.entry_name
                     ^ "` has path `" ^ entry.entry_path_text
                     ^ "`, expected `" ^ expected_entry.entry_path_text ^ "`");
                  if entry.entry_source_kind <> expected_entry.entry_source_kind then
                    add
                      ("pia.lock entry for `" ^ expected_entry.entry_name
                     ^ "` has source kind `" ^ entry.entry_source_kind
                     ^ "`, expected `" ^ expected_entry.entry_source_kind ^ "`");
                  if entry.entry_git_url <> expected_entry.entry_git_url then
                    add
                      ("pia.lock entry for `" ^ expected_entry.entry_name
                     ^ "` has git url `" ^ entry.entry_git_url
                     ^ "`, expected `" ^ expected_entry.entry_git_url ^ "`");
                  if entry.entry_git_rev <> expected_entry.entry_git_rev then
                    add
                      ("pia.lock entry for `" ^ expected_entry.entry_name
                     ^ "` has git rev `" ^ entry.entry_git_rev
                     ^ "`, expected `" ^ expected_entry.entry_git_rev
                     ^ "`; run `pia pion update`");
                  if entry.entry_checksum <> expected_entry.entry_checksum then
                    add
                      ("checksum mismatch for dependency `"
                     ^ expected_entry.entry_name
                     ^ "`: lock has `" ^ entry.entry_checksum
                     ^ "`, tree hashes to `" ^ expected_entry.entry_checksum
                     ^ "`");
                  if
                    entry.entry_contract_checksum
                    <> expected_entry.entry_contract_checksum
                  then
                    add
                      ("contract checksum mismatch for dependency `"
                     ^ expected_entry.entry_name
                     ^ "`: lock has `" ^ entry.entry_contract_checksum
                     ^ "`, tree hashes to `"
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
                   ^ "` is not in the resolved dependency graph; run \
                      `pia pion lock`"))
              lock.lock_dependencies;
            (match !errors with [] -> Ok () | _ -> Error (List.rev !errors)))

let copy_file source dest =
  match read_file source with
  | Error message -> Error message
  | Ok contents ->
      (try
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
      | Ok resolved ->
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
                List.rev (collect_tree_files root root "" [])
                |> List.sort (fun (left, _) (right, _) -> compare left right)
              in
              List.iter
                (fun (relative, source) ->
                  let dest = Filename.concat dest_root relative in
                  mkdir_p (Filename.dirname dest);
                  (match copy_file source dest with
                   | Ok () -> ()
                   | Error message ->
                       failures :=
                         Diagnostic.error ~code:"E_IO"
                           ~message:
                             ("cannot vendor `" ^ entry.entry_name ^ "` file `"
                            ^ relative ^ "`: " ^ message)
                           ~span:
                             (Span.empty ~file:project.lock_path) ()
                         :: !failures))
                files)
            resolved;
          (match !failures with
           | [] -> Ok vendor_root
           | _ -> Error (List.rev !failures)))

let init_project directory =
  let toml_path = Filename.concat directory "pia.toml" in
  if Sys.file_exists toml_path then
    Error
      [
        lock_error toml_path
          ("pia.toml already exists in `" ^ directory ^ "`");
      ]
  else
    let name =
      let rec trim_slash value =
        if
          String.length value > 1 && String.ends_with ~suffix:"/" value
        then
          trim_slash (String.sub value 0 (String.length value - 1))
        else value
      in
      Filename.basename (trim_slash directory)
    in
    let contents =
      "[package]\nname = \"" ^ name
      ^ "\"\nversion = \"0.1.0\"\n\n[dependencies]\n\n[policy]\nstrict = true\nrequire_trusted_imports = false\n"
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
            ~span:(Span.empty ~file:toml_path) ();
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
        Diagnostic.error ~code:"E_IO" ~message
          ~span:(Span.empty ~file:path) ();
      ]

let valid_dependency_name name =
  let length = String.length name in
  let is_name_char c =
    (c >= 'a' && c <= 'z')
    || (c >= 'A' && c <= 'Z')
    || (c >= '0' && c <= '9')
    || c = '_'
    || c = '-'
  in
  length > 0
  && (match name.[0] with
      | 'a' .. 'z' | 'A' .. 'Z' | '_' -> true
      | _ -> false)
  && (let rec loop index =
        index >= length || (is_name_char name.[index] && loop (index + 1))
      in
      loop 1)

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
  List.filteri
    (fun index _ -> index < first || index >= first + count)
    lines

let join_lines lines =
  String.concat "\n" lines
  ^ (if lines = [] then "" else "\n")

let take_lines lines count =
  List.filteri (fun index _ -> index < count) lines

let drop_lines lines count =
  List.filteri (fun index _ -> index >= count) lines

let add_dependency root name path_text =
  if not (valid_dependency_name name) then
    Error
      [
        lock_error (Filename.concat root "pia.toml")
          ("invalid dependency name `" ^ name ^ "`");
      ]
  else
    match load_project_at root with
    | Error diagnostics -> Error diagnostics
    | Ok project ->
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
               (Filename.concat (resolve_relative root path_text)
                  (name ^ ".pia"))
             || Sys.file_exists
                  (Filename.concat (resolve_relative root path_text) name))
        then
          Error
            [
              lock_error project.toml_path
                ("dependency path `" ^ path_text
               ^ "` does not contain module `" ^ name
               ^ "` (expected `" ^ name
               ^ ".pia` at the dependency root)");
            ]
        else
          (match read_file project.toml_path with
           | Error message ->
               Error
                 [
                   Diagnostic.error ~code:"E_IO" ~message
                     ~span:(Span.empty ~file:project.toml_path) ();
                 ]
           | Ok contents ->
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
               (match write_text_file project.toml_path (join_lines new_lines) with
                | Error _ as failure -> failure
                | Ok () -> (
                    match load_project_at root with
                    | Error diagnostics -> Error diagnostics
                    | Ok project -> write_lock project)))

let valid_git_url url =
  let length = String.length url in
  length > 0
  && url.[0] <> '-'
  &&
  let rec loop index =
    index >= length
    ||
    let c = url.[index] in
    c <> ' ' && c <> '\t' && c <> '"' && c <> '\'' && c <> '\n' && c <> '\\'
    && loop (index + 1)
  in
  loop 0

let valid_git_rev rev =
  let length = String.length rev in
  length > 0
  && rev.[0] <> '-' && rev.[0] <> '.'
  && not (String.contains rev ' ')
  &&
  let rec no_double_dot index =
    index + 1 >= length
    || not (rev.[index] = '.' && rev.[index + 1] = '.')
       && no_double_dot (index + 1)
  in
  no_double_dot 0
  &&
  let rec loop index =
    index >= length
    ||
    let c = rev.[index] in
    ((c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9')
     || c = '.' || c = '_' || c = '-' || c = '/')
    && loop (index + 1)
  in
  loop 0

let add_git_dependency root name url rev_opt =
  if not (valid_dependency_name name) then
    Error
      [
        lock_error (Filename.concat root "pia.toml")
          ("invalid dependency name `" ^ name ^ "`");
      ]
  else if not (valid_git_url url) then
    Error
      [
        lock_error (Filename.concat root "pia.toml")
          ("invalid git url `" ^ url ^ "`");
      ]
  else
    (match rev_opt with
     | Some rev when not (valid_git_rev rev) ->
         Error
           [
             lock_error (Filename.concat root "pia.toml")
               ("invalid git rev `" ^ rev ^ "`");
           ]
     | _ -> (
         match load_project_at root with
         | Error diagnostics -> Error diagnostics
         | Ok project ->
             if
               List.exists (fun dep -> dep.dep_name = name) project.dependencies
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
                   dep_version_req = None;
                   dep_root = git_cache_root name rev_opt;
                 }
               in
               (match ensure_git_checkout project.toml_path dep with
                | Error diagnostics -> Error diagnostics
                | Ok () ->
                    if
                      not
                        (Sys.file_exists
                           (Filename.concat dep.dep_root (name ^ ".pia"))
                         || Sys.file_exists
                              (Filename.concat dep.dep_root name))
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
                      (match read_file project.toml_path with
                       | Error message ->
                           Error
                             [
                               Diagnostic.error ~code:"E_IO" ~message
                                 ~span:(Span.empty ~file:project.toml_path) ();
                             ]
                       | Ok contents ->
                           let lines = String.split_on_char '\n' contents in
                           let lines =
                             match List.rev lines with
                             | "" :: rest -> List.rev rest
                             | _ -> lines
                           in
                           let entry =
                             name ^ " = { git = \"" ^ toml_escape url ^ "\""
                             ^
                             (match rev_opt with
                              | Some rev ->
                                  ", rev = \"" ^ toml_escape rev ^ "\""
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
                           (match
                              write_text_file project.toml_path
                                (join_lines new_lines)
                            with
                            | Error _ as failure -> failure
                            | Ok () -> (
                                match load_project_at root with
                                | Error diagnostics -> Error diagnostics
                                | Ok project -> write_lock project))))))

let remove_dependency root name =
  match load_project_at root with
  | Error diagnostics -> Error diagnostics
  | Ok project ->
      if not (List.exists (fun dep -> dep.dep_name = name) project.dependencies)
      then
        Error
          [
            lock_error project.toml_path
              ("dependency `" ^ name ^ "` is not in pia.toml");
          ]
      else
        (match read_file project.toml_path with
         | Error message ->
             Error
               [
                 Diagnostic.error ~code:"E_IO" ~message
                   ~span:(Span.empty ~file:project.toml_path) ();
               ]
         | Ok contents ->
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
             (match write_text_file project.toml_path (join_lines lines) with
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
