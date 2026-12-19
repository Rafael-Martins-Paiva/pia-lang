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

let keywords =
  [
    "def";
    "record";
    "enum";
    "opaque";
    "match";
    "case";
    "if";
    "else";
    "elif";
    "while";
    "for";
    "break";
    "continue";
    "fn";
    "return";
    "from";
    "import";
    "as";
    "with";
    "raise";
    "try";
    "finally";
    "errdefer";
    "exception";
    "module";
    "pure";
    "unsafe";
    "extern";
    "borrow";
    "spawn_scope";
    "select";
    "async";
    "let";
    "mut";
    "rec";
    "type";
    "trait";
    "extends";
    "impl";
    "where";
    "in";
    "and";
    "or";
    "not";
    "is";
    "unit";
    "bool";
    "int";
    "float";
    "str";
    "bytes";
    "true";
    "false";
  ]

let keyword_set =
  let table = Hashtbl.create 64 in
  List.iter (fun word -> Hashtbl.replace table word ()) keywords;
  table

let is_keyword word = Hashtbl.mem keyword_set word

let kind_name = function
  | Ident _ -> "identifier"
  | Keyword keyword -> "keyword `" ^ keyword ^ "`"
  | IntLit _ -> "integer literal"
  | FloatLit _ -> "float literal"
  | StrLit _ -> "string literal"
  | BytesLit _ -> "bytes literal"
  | CharLit _ -> "character literal"
  | FStringLit _ -> "f-string"
  | Attribute _ -> "attribute"
  | Op op -> "`" ^ op ^ "`"
  | Newline -> "end of line"
  | Indent -> "indented block"
  | Dedent -> "end of block"
  | Eof -> "end of file"
