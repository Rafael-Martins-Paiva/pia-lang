open Cli_common

let run_new directory =
  if directory = "" then
    Error [ usage_diagnostic "`pia new` requires a non-empty directory name" ]
  else if Sys.file_exists directory then
    Error [ io_diagnostic directory "destination already exists" ]
  else
    try
      Sys.mkdir directory 0o755;
      let write_file name contents =
        let channel = open_out_bin (Filename.concat directory name) in
        Fun.protect
          ~finally:(fun () -> close_out_noerr channel)
          (fun () -> output_string channel contents)
      in
      (* A manifest with no [package] src: the convention default
         makes the project directory the import root, so modules in
         subfolders import as `from auth.users import ...` from
         anywhere in the project. The empty lock keeps a fresh
         project checkable before any dependency is pinned. *)
      let package_name = String.escaped (Filename.basename directory) in
      write_file "pia.toml"
        ("[package]\nname = \"" ^ package_name ^ "\"\nversion = \"0.0.0\"\n");
      write_file "pia.lock" "{\"version\":1,\"dependencies\":[]}\n";
      write_file "main.pia"
        "from std_io import print\n\n\
         def main() -> unit:\n\
        \    print(\"hello, pia\")\n";
      print_endline directory;
      Ok ()
    with Sys_error message -> Error [ io_diagnostic directory message ]

let generated_artifact name =
  Filename.check_suffix name ".exe"
  || Filename.check_suffix name ".exe.c"
  || Filename.check_suffix name ".exe.c.map.json"
  || Filename.check_suffix name ".build.log"
  || Filename.check_suffix name ".test.log"
  || Filename.check_suffix name ".piai"
  || Filename.check_suffix name ".test"

let rec scan_clean directory removed =
  let entries =
    try Array.to_list (Sys.readdir directory) |> List.sort String.compare
    with Sys_error _ -> []
  in
  List.fold_left
    (fun removed name ->
      if name.[0] = '.' || name = "_build" then removed
      else
        let path = Filename.concat directory name in
        if Sys.is_directory path then scan_clean path removed
        else if generated_artifact name then
          try
            Sys.remove path;
            removed + 1
          with Sys_error _ -> removed
        else removed)
    removed entries

let run_clean directory =
  if not (Sys.file_exists directory) then
    Error [ io_diagnostic directory "directory does not exist" ]
  else if not (Sys.is_directory directory) then
    Error [ io_diagnostic directory "clean target is not a directory" ]
  else
    let removed = scan_clean directory 0 in
    Printf.printf "cleaned=%d\n" removed;
    Ok ()
