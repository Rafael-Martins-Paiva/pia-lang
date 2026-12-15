type error = {
  code : string;
  message : string;
  span : Span.t option;
  notes : string list;
  hints : string list;
}

exception Check_error of error

let current_span = Check_session.current_span

let fail ~code ~message ?span ?(notes = []) ?(hints = []) () =
  let span = match span with Some _ -> span | None -> !current_span in
  raise (Check_error { code; message; span; notes; hints })
