type kind =
  | Ident of string
  | Keyword of string
  | IntLit of string
  | FloatLit of string
  | StrLit of string
  | BytesLit of string
  | CharLit of int
  | FStringLit of (bool * string) list
  | Attribute of string
  | Op of string
  | Newline
  | Indent
  | Dedent
  | Eof

type t = { kind : kind; span : Span.t }

val keywords : string list
val keyword_set : (string, unit) Hashtbl.t
val is_keyword : string -> bool
val kind_name : kind -> string
