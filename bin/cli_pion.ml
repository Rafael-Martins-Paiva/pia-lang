open Cli_common

let with_project directory action =
  match Pia.Project.load_project_at directory with
  | Error diagnostics -> Error diagnostics
  | Ok project -> action project

let parse_git_spec spec =
  (* Form: git:<url>[@<rev>]; the rev separator is the last `@`
     whose tail contains no `/` (ssh urls carry an earlier `@`). *)
  let rest = String.sub spec 4 (String.length spec - 4) in
  let length = String.length rest in
  let rec scan index found =
    if index >= length then found
    else
      match rest.[index] with
      | '/' -> scan (index + 1) None
      | '@' -> scan (index + 1) (Some index)
      | _ -> scan (index + 1) found
  in
  match scan 0 None with
  | Some at_index when at_index + 1 < length ->
      ( String.sub rest 0 at_index,
        Some (String.sub rest (at_index + 1) (length - at_index - 1)) )
  | _ -> (rest, None)

let parse_registry_spec spec =
  (* Form: registry:<req>[@<registry-dir>]; a version requirement
     never contains `@` or `/`, so the first `@` separates the
     registry directory (which may itself contain slashes). *)
  let rest = String.sub spec 9 (String.length spec - 9) in
  match String.index_opt rest '@' with
  | Some at_index when at_index + 1 < String.length rest ->
      ( String.sub rest 0 at_index,
        String.sub rest (at_index + 1) (String.length rest - at_index - 1) )
  | _ -> (rest, "default")

let run_pion_sign key_path directory =
  let directory = if directory = "" then "." else directory in
  match Pia.Project.load_project_at directory with
  | Error diagnostics -> Error diagnostics
  | Ok project -> (
      match Pia.Project.sign_lock project key_path with
      | Ok () ->
          print_endline (Pia.Project.lock_signature_path project);
          Ok ()
      | Error diagnostics -> Error diagnostics)

let run_pion_add name spec directory =
  if String.starts_with ~prefix:"registry:" spec then
    let req, registry_text = parse_registry_spec spec in
    match
      Pia.Project.add_registry_dependency directory name req registry_text
    with
    | Ok () ->
        print_endline
          ("added " ^ name ^ " -> registry:" ^ req ^ "@" ^ registry_text);
        Ok ()
    | Error diagnostics -> Error diagnostics
  else if String.starts_with ~prefix:"git:" spec then
    let url, rev_opt = parse_git_spec spec in
    match Pia.Project.add_git_dependency directory name url rev_opt with
    | Ok () ->
        print_endline
          ("added " ^ name ^ " -> git:" ^ url
          ^
          (match rev_opt with Some rev -> "@" ^ rev | None -> ""));
        Ok ()
    | Error diagnostics -> Error diagnostics
  else
    match Pia.Project.add_dependency directory name spec with
    | Ok () ->
        print_endline ("added " ^ name ^ " -> " ^ spec);
        Ok ()
    | Error diagnostics -> Error diagnostics

let run_pion_remove name directory =
  match Pia.Project.remove_dependency directory name with
  | Ok () ->
      print_endline ("removed " ^ name);
      Ok ()
  | Error diagnostics -> Error diagnostics

let run_pion_update name_opt directory =
  match Pia.Project.update_dependencies directory name_opt with
  | Ok () ->
      print_endline
        (Filename.concat directory "pia.lock" ^ " updated");
      Ok ()
  | Error diagnostics -> Error diagnostics

let run_pion action directory =
  let directory = if directory = "" then "." else directory in
  match action with
  | "init" ->
      (if not (Sys.file_exists directory) then
         try Sys.mkdir directory 0o755 with Sys_error _ -> ());
      (match Pia.Project.init_project directory with
      | Ok () ->
          print_endline (Filename.concat directory "pia.toml");
          Ok ()
      | Error diagnostics -> Error diagnostics)
  | "lock" ->
      with_project directory (fun project ->
          match Pia.Project.write_lock project with
          | Ok () ->
              print_endline project.Pia.Project.lock_path;
              Ok ()
          | Error diagnostics -> Error diagnostics)
  | "install" ->
      with_project directory (fun project ->
          match Pia.Project.install_project project with
          | Ok vendor_root ->
              print_endline ("installed dependencies under " ^ vendor_root);
              Ok ()
          | Error diagnostics -> Error diagnostics)
  | "verify" ->
      with_project directory (fun project ->
          match Pia.Project.verify_project project with
          | Ok () ->
              print_endline "lock ok";
              Ok ()
          | Error diagnostics -> Error diagnostics)
  | _ ->
      Error
        [
          usage_diagnostic
            ("unknown pion action `" ^ action
            ^ "`; expected lock, install, verify or init");
        ]
