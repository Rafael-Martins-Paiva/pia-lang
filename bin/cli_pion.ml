open Cli_common

let with_project directory action =
  match Pia.Project.load_project_at directory with
  | Error diagnostics -> Error diagnostics
  | Ok project -> action project

let run_pion_add name path directory =
  match Pia.Project.add_dependency directory name path with
  | Ok () ->
      print_endline ("added " ^ name ^ " -> " ^ path);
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
