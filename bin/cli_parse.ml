module Driver = Pia.Driver
module Check_session = Pia__Check_session

open Cli_common

type check_request = { source_name : string; options : Driver.options }

type test_options = {
  test_timeout_secs : int; (* 0 = no timeout *)
  test_filter : string option;
  test_jobs : int;
}

let default_test_options =
  { test_timeout_secs = 0; test_filter = None; test_jobs = 1 }

type command =
  | Check of check_request
  | Check_json of check_request
  | Contract of check_request
  | Build of check_request
  | Run of check_request * string list
  | Test of check_request * test_options
  | Test_snapshot of (check_request * test_options) * bool
  | Fmt of string * bool * bool
  | Doc of check_request
  | New of string
  | Clean of string
  | Explain of string
  | Repl
  | Lsp
  | Debug_adapter
  | Watch of check_request * string * bool
  | Cache of string * string option
  | Pion of string * string
  | Pion_add of string * string * string (* name, path, directory *)
  | Pion_remove of string * string (* name, directory *)
  | Pion_update of string option * string (* name opt, directory *)
  | Pion_sign of string * string (* keyfile, directory *)
  | Keygen of string
  | Version
  | Help
let add_unseal options value =
  { options with Check_session.unseal = options.Check_session.unseal @ [ value ] }
let parse_fmt args =
  let rec loop source_name write check remaining =
    match remaining with
    | [] -> (
        match source_name with
        | None -> Error [ usage_diagnostic "missing source file" ]
        | Some name -> Ok (name, write, check))
    | "--write" :: rest | "-w" :: rest -> loop source_name true check rest
    | "--check" :: rest -> loop source_name write true rest
    | arg :: _ when String.starts_with ~prefix:"--" arg ->
        Error [ usage_diagnostic ("unknown option `" ^ arg ^ "`") ]
    | value :: rest -> (
        match source_name with
        | None -> loop (Some value) write check rest
        | Some _ -> Error [ usage_diagnostic "multiple source files" ])
  in
  loop None false false args

let parse_watch args =
  let rec loop source_name action once remaining =
    match remaining with
    | [] ->
        let source_name =
          match source_name with None -> "main.pia" | Some name -> name
        in
        Ok (source_name, action, once)
    | "--once" :: rest -> loop source_name action true rest
    | value :: rest
      when Option.is_some source_name
           && (value = "check" || value = "build" || value = "run"
             || value = "test") ->
        loop source_name value once rest
    | value :: rest -> (
        match source_name with
        | None -> loop (Some value) action once rest
        | Some _ -> Error [ usage_diagnostic "multiple source files" ])
  in
  loop None "check" false args

let parse_check args =
  let rec loop options source_name remaining =
    match remaining with
    | [] -> (
        match source_name with
        | None -> Error [ usage_diagnostic "missing source file" ]
        | Some name -> Ok { source_name = name; options })
    | "--release" :: rest ->
        loop
          {
            options with
            Check_session.release = true;
            Check_session.strict = true;
          }
          source_name rest
    | "--strict" :: rest ->
        loop { options with Check_session.strict = true } source_name rest
    | "--debug" :: rest ->
        loop { options with Check_session.debug_hooks = true } source_name rest
    | "--object" :: rest ->
        loop { options with Check_session.emit_object = true } source_name rest
    | "--no-cache" :: rest ->
        loop { options with Check_session.cache_enabled = false } source_name rest
    | "--cache-dir" :: value :: rest ->
        loop { options with Check_session.cache_dir = Some value } source_name rest
    | arg :: rest when String.starts_with ~prefix:"--cache-dir=" arg ->
        let value =
          String.sub arg (String.length "--cache-dir=")
            (String.length arg - String.length "--cache-dir=")
        in
        loop { options with Check_session.cache_dir = Some value } source_name rest
    | "--no-expose-all" :: rest ->
        loop { options with Check_session.no_expose_all = true } source_name rest
    | arg :: rest when String.starts_with ~prefix:"--unseal=" arg ->
        let value = String.sub arg 9 (String.length arg - 9) in
        loop (add_unseal options value) source_name rest
    | "--unseal" :: value :: rest ->
        loop (add_unseal options value) source_name rest
    | "--trust-root" :: value :: rest ->
        loop
          {
            options with
            Check_session.trust_roots = options.Check_session.trust_roots @ [ value ];
          }
          source_name rest
    | "--trust-revoke" :: value :: rest ->
        loop
          {
            options with
            Check_session.trust_revocations =
              options.Check_session.trust_revocations @ [ value ];
          }
          source_name rest
    | "--sign-key" :: value :: rest ->
        loop
          { options with Check_session.sign_key_path = Some value }
          source_name rest
    | arg :: rest when String.starts_with ~prefix:"--trust-root=" arg ->
        let value = String.sub arg 13 (String.length arg - 13) in
        loop
          {
            options with
            Check_session.trust_roots = options.Check_session.trust_roots @ [ value ];
          }
          source_name rest
    | arg :: rest when String.starts_with ~prefix:"--trust-revoke=" arg ->
        let value = String.sub arg 15 (String.length arg - 15) in
        loop
          {
            options with
            Check_session.trust_revocations =
              options.Check_session.trust_revocations @ [ value ];
          }
          source_name rest
    | arg :: rest when String.starts_with ~prefix:"--sign-key=" arg ->
        let value = String.sub arg 11 (String.length arg - 11) in
        loop
          { options with Check_session.sign_key_path = Some value }
          source_name rest
    | "--c-file" :: value :: rest ->
        loop
          {
            options with
            Check_session.extra_c_files =
              options.Check_session.extra_c_files @ [ value ];
          }
          source_name rest
    | arg :: rest when String.starts_with ~prefix:"--c-file=" arg ->
        let value =
          String.sub arg (String.length "--c-file=")
            (String.length arg - String.length "--c-file=")
        in
        loop
          {
            options with
            Check_session.extra_c_files =
              options.Check_session.extra_c_files @ [ value ];
          }
          source_name rest
    | arg :: _ when String.starts_with ~prefix:"--" arg ->
        Error [ usage_diagnostic ("unknown option `" ^ arg ^ "`") ]
    | value :: rest -> (
        match source_name with
        | None -> loop options (Some value) rest
        | Some _ -> Error [ usage_diagnostic "multiple source files" ])
  in
  loop Driver.default_options None args

let parse_argv argv =
  match Array.to_list argv with
  | [] -> Ok Help
  | _program :: args -> (
      match args with
      | [] -> Ok Help
      | [ "help" ] | [ "--help" ] | [ "-h" ] -> Ok Help
      | [ "version" ] | [ "--version" ] -> Ok Version
      | "check" :: rest -> (
          let json = List.mem "--json" rest in
          let rest = List.filter (fun argument -> argument <> "--json") rest in
          match parse_check rest with
          | Ok request ->
              if json then Ok (Check_json request) else Ok (Check request)
          | Error diagnostics -> Error diagnostics)
      | "cache" :: action :: rest -> (
          let parse_dir args =
            match args with
            | [] -> Ok None
            | [ "--cache-dir"; value ] -> Ok (Some value)
            | [ arg ] when String.starts_with ~prefix:"--cache-dir=" arg ->
                Ok
                  (Some
                     (String.sub arg (String.length "--cache-dir=")
                        (String.length arg - String.length "--cache-dir=")))
            | _ ->
                Error
                  [ usage_diagnostic "`pia cache` accepts [--cache-dir <dir>]" ]
          in
          if action <> "info" && action <> "clear" then
            Error
              [ usage_diagnostic "`pia cache` expects `info` or `clear`" ]
          else
            Result.map (fun dir -> Cache (action, dir)) (parse_dir rest))
      | "pion" :: action :: rest -> (
          match action with
          | "add" -> (
              match rest with
              | [ name; path ] -> Ok (Pion_add (name, path, "."))
              | [ name; path; directory ] ->
                  Ok (Pion_add (name, path, directory))
              | _ ->
                  Error
                    [
                      usage_diagnostic
                        "`pia pion add` expects <name> <path|git:url[@rev]> [directory]";
                    ])
          | "remove" -> (
              match rest with
              | [ name ] -> Ok (Pion_remove (name, "."))
              | [ name; directory ] -> Ok (Pion_remove (name, directory))
              | _ ->
                  Error
                    [
                      usage_diagnostic
                        "`pia pion remove` expects <name> [directory]";
                    ])
          | "sign" -> (
              match rest with
              | [ key ] -> Ok (Pion_sign (key, "."))
              | [ key; directory ] -> Ok (Pion_sign (key, directory))
              | _ ->
                  Error
                    [
                      usage_diagnostic
                        "`pia pion sign` expects <keyfile> [directory]";
                    ])
          | "update" -> (
              match rest with
              | [] -> Ok (Pion_update (None, "."))
              | [ name ] -> Ok (Pion_update (Some name, "."))
              | [ name; directory ] ->
                  Ok (Pion_update (Some name, directory))
              | _ ->
                  Error
                    [
                      usage_diagnostic
                        "`pia pion update` expects [name] [directory]";
                    ])
          | _ -> (
              match rest with
              | [] -> Ok (Pion (action, "."))
              | [ directory ] -> Ok (Pion (action, directory))
              | _ :: _ ->
                  Error
                    [ usage_diagnostic "pia pion takes at most a directory" ]))
      | "contract" :: rest ->
          Result.map (fun request -> Contract request) (parse_check rest)
      | "build" :: rest ->
          Result.map (fun request -> Build request) (parse_check rest)
      | "run" :: rest ->
          (* Arguments after `--` belong to the program, not to pia;
             they are forwarded verbatim (including further `--`). *)
          let rec split_program_args = function
            | [] -> ([], [])
            | "--" :: program_args -> ([], program_args)
            | arg :: rest ->
                let pia_args, program_args = split_program_args rest in
                (arg :: pia_args, program_args)
          in
          let pia_args, program_args = split_program_args rest in
          Result.map
            (fun request -> Run (request, program_args))
            (parse_check pia_args)
      | "test" :: rest ->
          let snapshot =
            List.mem "--snapshot" rest || List.mem "--update-snapshots" rest
          in
          let update_snapshots = List.mem "--update-snapshots" rest in
          let positive_int flag value =
            match int_of_string_opt value with
            | Some n when n > 0 -> Ok n
            | _ ->
                Error [ usage_diagnostic ("`" ^ flag ^ "` expects a positive integer") ]
          in
          let rec extract options remaining =
            match remaining with
            | [] -> Ok (options, [])
            | "--timeout" :: value :: rest -> (
                match positive_int "--timeout" value with
                | Error _ as error -> error
                | Ok n ->
                    extract { options with test_timeout_secs = n } rest)
            | "--timeout" :: [] ->
                Error [ usage_diagnostic "`--timeout` expects seconds" ]
            | arg :: rest when String.starts_with ~prefix:"--timeout=" arg ->
                let value =
                  String.sub arg 10 (String.length arg - 10)
                in
                (match positive_int "--timeout" value with
                | Error _ as error -> error
                | Ok n ->
                    extract { options with test_timeout_secs = n } rest)
            | "--filter" :: value :: rest ->
                extract { options with test_filter = Some value } rest
            | "--filter" :: [] ->
                Error [ usage_diagnostic "`--filter` expects a substring" ]
            | arg :: rest when String.starts_with ~prefix:"--filter=" arg ->
                let value =
                  String.sub arg 9 (String.length arg - 9)
                in
                extract { options with test_filter = Some value } rest
            | "-j" :: value :: rest | "--jobs" :: value :: rest -> (
                match positive_int "--jobs" value with
                | Error _ as error -> error
                | Ok n -> extract { options with test_jobs = n } rest)
            | ("-j" | "--jobs") :: [] ->
                Error [ usage_diagnostic "`--jobs` expects a positive integer" ]
            | arg :: rest when String.starts_with ~prefix:"--jobs=" arg ->
                let value =
                  String.sub arg 7 (String.length arg - 7)
                in
                (match positive_int "--jobs" value with
                | Error _ as error -> error
                | Ok n -> extract { options with test_jobs = n } rest)
            | arg :: rest -> (
                match extract options rest with
                | Error _ as error -> error
                | Ok (options, rest) -> Ok (options, arg :: rest))
          in
          let extracted =
            rest
            |> List.filter
                 (fun argument ->
                   argument <> "--snapshot" && argument <> "--update-snapshots")
            |> extract default_test_options
          in
          (match extracted with
          | Error diagnostics -> Error diagnostics
          | Ok (test_options, rest) ->
              let request =
                parse_check (match rest with [] -> [ "." ] | _ -> rest)
              in
              Result.map
                (fun request ->
                  if snapshot then
                    Test_snapshot ((request, test_options), update_snapshots)
                  else Test (request, test_options))
                request)
      | "fmt" :: rest ->
          Result.map
            (fun (source_name, write, check) -> Fmt (source_name, write, check))
            (parse_fmt rest)
      | "doc" :: rest ->
          Result.map (fun request -> Doc request) (parse_check rest)
      | "new" :: [ name ] -> Ok (New name)
      | "new" :: _ ->
          Error [ usage_diagnostic "`pia new` expects one directory name" ]
      | "clean" :: [] -> Ok (Clean ".")
      | "clean" :: [ directory ] -> Ok (Clean directory)
      | "clean" :: _ ->
          Error [ usage_diagnostic "`pia clean` expects at most one directory" ]
      | "explain" :: [ code ] -> Ok (Explain (String.uppercase_ascii code))
      | "explain" :: _ ->
          Error [ usage_diagnostic "`pia explain` expects one diagnostic code" ]
      | "keygen" :: [ path ] -> Ok (Keygen path)
      | "keygen" :: _ ->
          Error [ usage_diagnostic "`pia keygen` expects one key file path" ]
      | [ "lsp" ] -> Ok Lsp
      | [ "debug" ] -> Ok Debug_adapter
      | "lsp" :: _ ->
          Error [ usage_diagnostic "`pia lsp` expects no arguments" ]
      | [ "repl" ] -> Ok Repl
      | "repl" :: _ ->
          Error [ usage_diagnostic "`pia repl` expects no arguments" ]
      | "watch" :: rest -> (
          match parse_watch rest with
          | Error diagnostics -> Error diagnostics
          | Ok (source_name, action, once) ->
              Ok
                (Watch
                   ( { source_name; options = Driver.default_options },
                     action,
                     once )))
      | command :: _ ->
          Error [ usage_diagnostic ("unknown command `" ^ command ^ "`") ])
