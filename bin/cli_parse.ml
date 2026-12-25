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
  (* Bounded by default: an unbounded test program hangs CI and can
     fill the log file forever. --timeout 0 explicitly disables. *)
  { test_timeout_secs = 120; test_filter = None; test_jobs = 1 }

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
  | Keygen of string
  | Version
  | Help

let add_unseal options value =
  {
    options with
    Check_session.unseal = options.Check_session.unseal @ [ value ];
  }

let parse_fmt args =
  let rec loop source_name write check remaining =
    match remaining with
    | [] -> (
        if write && check then
          Error
            [
              usage_diagnostic "`--write` and `--check` are mutually exclusive";
            ]
        else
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
        let action =
          match action with None -> "check" | Some action -> action
        in
        Ok (source_name, action, once)
    | "--once" :: rest -> loop source_name action true rest
    | value :: rest
      when value = "check" || value = "build" || value = "run" || value = "test"
      -> (
        match action with
        | Some _ ->
            Error
              [
                usage_diagnostic
                  "`pia watch` accepts at most one action \
                   (check|build|run|test)";
              ]
        | None -> loop source_name (Some value) once rest)
    | value :: rest -> (
        match source_name with
        | None -> loop (Some value) action once rest
        | Some _ ->
            Error
              [
                usage_diagnostic
                  ("unknown watch action `" ^ value
                 ^ "` (expected check|build|run|test)");
              ])
  in
  loop None None false args

let parse_check args =
  (* Valued options, table-driven: each entry is
     (flag, expected-value description, how to apply it). Both
     `--flag value` and `--flag=value` forms are accepted. *)
  let value_options =
    [
      ( "--cache-dir",
        "a directory",
        fun options value ->
          { options with Check_session.cache_dir = Some value } );
      ( "--unseal",
        "a module name or `*`",
        fun options value -> add_unseal options value );
      ( "--trust-root",
        "a file",
        fun options value ->
          {
            options with
            Check_session.trust_roots =
              options.Check_session.trust_roots @ [ value ];
          } );
      ( "--trust-revoke",
        "a file",
        fun options value ->
          {
            options with
            Check_session.trust_revocations =
              options.Check_session.trust_revocations @ [ value ];
          } );
      ( "--sign-key",
        "a key file",
        fun options value ->
          { options with Check_session.sign_key_path = Some value } );
      ( "--c-file",
        "a C file",
        fun options value ->
          {
            options with
            Check_session.extra_c_files =
              options.Check_session.extra_c_files @ [ value ];
          } );
    ]
  in
  let spec_for_flag flag =
    List.find_opt (fun (f, _, _) -> f = flag) value_options
  in
  let spec_for_eq arg =
    List.find_opt
      (fun (f, _, _) -> String.starts_with ~prefix:(f ^ "=") arg)
      value_options
  in
  let eq_value flag arg =
    String.sub arg
      (String.length flag + 1)
      (String.length arg - String.length flag - 1)
  in
  let missing_value (flag, expected, _) =
    Error [ usage_diagnostic ("`" ^ flag ^ "` expects " ^ expected) ]
  in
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
        loop
          { options with Check_session.cache_enabled = false }
          source_name rest
    | arg :: rest when Option.is_some (spec_for_eq arg) ->
        let flag, _, apply = Option.get (spec_for_eq arg) in
        let value = eq_value flag arg in
        if value = "" then missing_value (Option.get (spec_for_eq arg))
        else loop (apply options value) source_name rest
    | arg :: value :: rest when Option.is_some (spec_for_flag arg) ->
        if value = "" then missing_value (Option.get (spec_for_flag arg))
        else
          let _, _, apply = Option.get (spec_for_flag arg) in
          loop (apply options value) source_name rest
    | "--no-expose-all" :: rest ->
        loop
          { options with Check_session.no_expose_all = true }
          source_name rest
    | arg :: [] when Option.is_some (spec_for_flag arg) ->
        missing_value (Option.get (spec_for_flag arg))
    | "--help" :: _ | "-h" :: _ ->
        Error
          [
            usage_diagnostic "`--help` and `-h` are only accepted as `pia help`";
          ]
    | arg :: _ when String.starts_with ~prefix:"--" arg ->
        Error [ usage_diagnostic ("unknown option `" ^ arg ^ "`") ]
    | value :: rest -> (
        match source_name with
        | None -> loop options (Some value) rest
        | Some _ -> Error [ usage_diagnostic "multiple source files" ])
  in
  loop Driver.default_options None args

type restricted_command =
  | Check_command
  | Contract_command
  | Build_command
  | Run_command
  | Test_command
  | Doc_command

let validate_options kind (options : Driver.options) =
  let {
    Check_session.emit_object;
    debug_hooks;
    extra_c_files;
    cache_dir;
    cache_enabled;
    sign_key_path;
    _;
  } =
    options
  in
  let cache_flags =
    [
      (Option.is_some cache_dir, "--cache-dir");
      (not cache_enabled, "--no-cache");
    ]
  in
  let build_flags =
    [
      (emit_object, "--object");
      (debug_hooks, "--debug");
      (extra_c_files <> [], "--c-file");
    ]
    @ cache_flags
  in
  let sign_flag = [ (Option.is_some sign_key_path, "--sign-key") ] in
  let forbidden =
    match kind with
    | Check_command | Doc_command -> build_flags @ sign_flag
    | Contract_command -> build_flags
    | Build_command -> sign_flag
    | Run_command -> [ (emit_object, "--object") ] @ sign_flag
    | Test_command ->
        [ (emit_object, "--object"); (debug_hooks, "--debug") ] @ sign_flag
  in
  match List.find_opt (fun (bad, _) -> bad) forbidden with
  | Some (_, flag) ->
      Error [ usage_diagnostic (flag ^ " is not valid for this command") ]
  | None -> Ok ()

let parse_for kind args =
  match parse_check args with
  | Error _ as error -> error
  | Ok request -> (
      match validate_options kind request.options with
      | Ok () -> Ok request
      | Error _ as error -> error)

let parse_argv argv =
  match Array.to_list argv with
  | [] -> Ok Help
  | _program :: args -> (
      match args with
      | [] -> Ok Help
      | [ "help" ] | [ "--help" ] | [ "-h" ] -> Ok Help
      | ("help" | "--help" | "-h") :: _ :: _ ->
          Error [ usage_diagnostic "`pia help` expects no arguments" ]
      | [ "version" ] | [ "--version" ] -> Ok Version
      | ("version" | "--version") :: _ :: _ ->
          Error [ usage_diagnostic "`pia version` expects no arguments" ]
      | "check" :: rest -> (
          let json = List.mem "--json" rest in
          let rest = List.filter (fun argument -> argument <> "--json") rest in
          match parse_for Check_command rest with
          | Ok request ->
              if json then Ok (Check_json request) else Ok (Check request)
          | Error diagnostics -> Error diagnostics)
      | "cache" :: [] ->
          Error [ usage_diagnostic "`pia cache` expects `info` or `clear`" ]
      | "cache" :: action :: rest ->
          let parse_dir args =
            match args with
            | [] -> Ok None
            | [ "--cache-dir"; value ] -> Ok (Some value)
            | [ arg ] when String.starts_with ~prefix:"--cache-dir=" arg ->
                Ok
                  (Some
                     (String.sub arg
                        (String.length "--cache-dir=")
                        (String.length arg - String.length "--cache-dir=")))
            | _ ->
                Error
                  [ usage_diagnostic "`pia cache` accepts [--cache-dir <dir>]" ]
          in
          if action <> "info" && action <> "clear" then
            Error [ usage_diagnostic "`pia cache` expects `info` or `clear`" ]
          else Result.map (fun dir -> Cache (action, dir)) (parse_dir rest)
      | "contract" :: rest ->
          Result.map
            (fun request -> Contract request)
            (parse_for Contract_command rest)
      | "build" :: rest ->
          Result.map
            (fun request -> Build request)
            (parse_for Build_command rest)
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
            (parse_for Run_command pia_args)
      | "test" :: rest -> (
          let snapshot =
            List.mem "--snapshot" rest || List.mem "--update-snapshots" rest
          in
          let update_snapshots = List.mem "--update-snapshots" rest in
          let positive_int flag value =
            match int_of_string_opt value with
            | Some n when n > 0 -> Ok n
            | _ ->
                Error
                  [
                    usage_diagnostic
                      ("`" ^ flag ^ "` expects a positive integer");
                  ]
          in
          let nonnegative_int flag value =
            match int_of_string_opt value with
            | Some n when n >= 0 -> Ok n
            | _ ->
                Error
                  [
                    usage_diagnostic
                      ("`" ^ flag ^ "` expects a non-negative integer");
                  ]
          in
          let rec extract options remaining =
            match remaining with
            | [] -> Ok (options, [])
            | "--timeout" :: value :: rest -> (
                match nonnegative_int "--timeout" value with
                | Error _ as error -> error
                | Ok n -> extract { options with test_timeout_secs = n } rest)
            | "--timeout" :: [] ->
                Error [ usage_diagnostic "`--timeout` expects seconds" ]
            | arg :: rest when String.starts_with ~prefix:"--timeout=" arg -> (
                let value =
                  String.sub arg
                    (String.length "--timeout=")
                    (String.length arg - String.length "--timeout=")
                in
                match nonnegative_int "--timeout" value with
                | Error _ as error -> error
                | Ok n -> extract { options with test_timeout_secs = n } rest)
            | "--filter" :: value :: rest ->
                extract { options with test_filter = Some value } rest
            | "--filter" :: [] ->
                Error [ usage_diagnostic "`--filter` expects a substring" ]
            | arg :: rest when String.starts_with ~prefix:"--filter=" arg ->
                let value =
                  String.sub arg
                    (String.length "--filter=")
                    (String.length arg - String.length "--filter=")
                in
                extract { options with test_filter = Some value } rest
            | "-j" :: value :: rest | "--jobs" :: value :: rest -> (
                match positive_int "--jobs" value with
                | Error _ as error -> error
                | Ok n -> extract { options with test_jobs = n } rest)
            | ("-j" | "--jobs") :: [] ->
                Error [ usage_diagnostic "`--jobs` expects a positive integer" ]
            | arg :: rest when String.starts_with ~prefix:"--jobs=" arg -> (
                let value =
                  String.sub arg (String.length "--jobs=")
                    (String.length arg - String.length "--jobs=")
                in
                match positive_int "--jobs" value with
                | Error _ as error -> error
                | Ok n -> extract { options with test_jobs = n } rest)
            | arg :: rest -> (
                match extract options rest with
                | Error _ as error -> error
                | Ok (options, rest) -> Ok (options, arg :: rest))
          in
          let extracted =
            rest
            |> List.filter (fun argument ->
                   argument <> "--snapshot" && argument <> "--update-snapshots")
            |> extract default_test_options
          in
          match extracted with
          | Error diagnostics -> Error diagnostics
          | Ok (test_options, rest) ->
              let request =
                parse_for Test_command
                  (match rest with [] -> [ "." ] | _ -> rest)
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
          Result.map (fun request -> Doc request) (parse_for Doc_command rest)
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
      | "debug" :: _ ->
          Error [ usage_diagnostic "`pia debug` expects no arguments" ]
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
