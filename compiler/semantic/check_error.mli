type error = {
  code : string;
  message : string;
  span : Span.t option;
  notes : string list;
  hints : string list;
}

exception Check_error of error
exception Errors of Diagnostic.t list

val current_span : Span.t option ref

val fail :
  code:string ->
  message:string ->
  ?span:Span.t ->
  ?notes:string list ->
  ?hints:string list ->
  unit ->
  'a
