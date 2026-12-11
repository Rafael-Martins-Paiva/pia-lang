type severity =
  | Error
  | Warning

type t = {
  severity : severity;
  code : string;
  span : Span.t option;
  message : string;
  notes : string list;
  hints : string list;
}

val make :
  severity:severity ->
  code:string ->
  message:string ->
  ?span:Span.t ->
  ?notes:string list ->
  ?hints:string list ->
  unit ->
  t

val error :
  code:string ->
  message:string ->
  ?span:Span.t ->
  ?notes:string list ->
  ?hints:string list ->
  unit ->
  t

val warning :
  code:string ->
  message:string ->
  ?span:Span.t ->
  ?notes:string list ->
  ?hints:string list ->
  unit ->
  t

val render : t -> string
val render_all : t list -> string
val render_json : t list -> string
