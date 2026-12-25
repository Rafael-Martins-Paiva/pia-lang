module Diagnostic = Pia.Diagnostic

let failures = ref []

let check name condition =
  if condition then Printf.printf "ok - %s\n" name
  else (
    failures := name :: !failures;
    Printf.eprintf "not ok - %s\n" name)

let check_string name expected actual =
  check name (String.equal expected actual);
  if not (String.equal expected actual) then
    Printf.eprintf "  expected: %s\n  actual:   %s\n" expected actual

let string_contains haystack needle =
  let needle_length = String.length needle in
  let rec contains index =
    if index + needle_length > String.length haystack then false
    else if String.sub haystack index needle_length = needle then true
    else contains (index + 1)
  in
  if needle_length = 0 then true else contains 0

let diagnostic name = Diagnostic.error ~code:"E_TEST" ~message:name ()

let check_ok name source =
  match
    Pia.check_source ~source_name:"test.pia" ~contents:source
      ~options:
        { Pia.Driver.default_options with Pia__Check_session.strict = false }
      ()
  with
  | Ok () -> check name true
  | Error diagnostics ->
      check name false;
      prerr_endline (Diagnostic.render_all diagnostics)

let expect_error name expected_code source =
  match
    Pia.check_source ~source_name:"test.pia" ~contents:source
      ~options:
        { Pia.Driver.default_options with Pia__Check_session.strict = false }
      ()
  with
  | Ok () ->
      check name false;
      Printf.eprintf "  expected error %s, got success\n" expected_code
  | Error diagnostics ->
      let passed =
        List.exists
          (fun reported -> reported.Diagnostic.code = expected_code)
          diagnostics
      in
      check name passed;
      if not passed then prerr_endline (Diagnostic.render_all diagnostics)

let expect_errors name expected_codes source =
  match
    Pia.check_source ~source_name:"test.pia" ~contents:source
      ~options:
        { Pia.Driver.default_options with Pia__Check_session.strict = false }
      ()
  with
  | Ok () ->
      check name false;
      Printf.eprintf "  expected errors %s, got success\n"
        (String.concat ", " expected_codes)
  | Error diagnostics ->
      let errors =
        List.filter
          (fun reported -> reported.Diagnostic.severity = Diagnostic.Error)
          diagnostics
      in
      let passed =
        List.length errors = List.length expected_codes
        && List.for_all
             (fun expected_code ->
               List.exists
                 (fun reported -> reported.Diagnostic.code = expected_code)
                 errors)
             expected_codes
      in
      check name passed;
      if not passed then prerr_endline (Diagnostic.render_all diagnostics)

let expect_warning name expected_code source =
  match
    Pia.check_source_with_warnings ~source_name:"test.pia" ~contents:source
      ~options:
        { Pia.Driver.default_options with Pia__Check_session.strict = false }
      ()
  with
  | Ok warnings ->
      let passed =
        List.exists
          (fun reported ->
            reported.Diagnostic.code = expected_code
            && reported.Diagnostic.severity = Diagnostic.Warning)
          warnings
      in
      check name passed;
      if not passed then prerr_endline (Diagnostic.render_all warnings)
  | Error diagnostics ->
      check name false;
      prerr_endline (Diagnostic.render_all diagnostics)

let expect_no_warnings name source =
  match
    Pia.check_source_with_warnings ~source_name:"test.pia" ~contents:source
      ~options:
        { Pia.Driver.default_options with Pia__Check_session.strict = false }
      ()
  with
  | Ok [] -> check name true
  | Ok warnings ->
      check name false;
      prerr_endline (Diagnostic.render_all warnings)
  | Error diagnostics ->
      check name false;
      prerr_endline (Diagnostic.render_all diagnostics)

let finish tests =
  List.iter
    (fun run ->
      (* We cannot easily print the name of the closure, but we can wrap them or print progress *)
      run ())
    tests;
  match !failures with
  | [] -> print_endline "all tests passed"
  | names ->
      Printf.eprintf "%d test(s) failed\n" (List.length names);
      List.iter (Printf.eprintf "  %s\n") (List.rev names);
      exit 1
