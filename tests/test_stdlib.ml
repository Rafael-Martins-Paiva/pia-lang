let () =
  let root_directory =
    match Sys.getenv_opt "DUNE_SOURCEROOT" with
    | Some root -> root
    | None -> Sys.getcwd ()
  in
  let pia = Filename.concat root_directory "_build/default/bin/main.exe" in
  let test_directory = Filename.concat root_directory "stdlib/tests" in
  let command =
    "cd "
    ^ Filename.quote root_directory
    ^ " && " ^ Filename.quote pia ^ " test "
    ^ Filename.quote test_directory
  in
  let status = Sys.command command in
  if status <> 0 then exit status
