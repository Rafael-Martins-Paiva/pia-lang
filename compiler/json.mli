type t =
  | Null
  | Bool of bool
  | Int of int
  | Float of float
  | Str of string
  | Arr of t list
  | Obj of (string * t) list

exception Parse_error of string

val parse : string -> t
val render : t -> string
val canonical_render : t -> string
val get : string -> t -> t option
val as_string : t -> string option
val as_int : t -> int option
