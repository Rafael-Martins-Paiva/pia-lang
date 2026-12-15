type error = {
  code : string;
  message : string;
  span : Span.t option;
  notes : string list;
  hints : string list;
}

exception Check_error of error

(* Multiple independent failures collected in one pass (multi-error
   recovery at module/function granularity). The driver expands this
   into the full diagnostic list. *)
exception Errors of Diagnostic.t list

let current_span = Check_session.current_span

let fail ~code ~message ?span ?(notes = []) ?(hints = []) () =
  let span = match span with Some _ -> span | None -> !current_span in
  raise (Check_error { code; message; span; notes; hints })
