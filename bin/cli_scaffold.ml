open Cli_common

let run_new directory =
  if directory = "" then
    Error [ usage_diagnostic "`pia new` requires a non-empty directory name" ]
  else if Sys.file_exists directory then
    Error [ io_diagnostic directory "destination already exists" ]
  else
    try
      Sys.mkdir directory 0o755;
      let source_name = Filename.concat directory "main.pia" in
      let channel = open_out_bin source_name in
      Fun.protect
        ~finally:(fun () -> close_out_noerr channel)
        (fun () ->
          output_string channel
            "from std_io import print\n\ndef main() -> unit:\n    print(\"hello, pia\")\n");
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
