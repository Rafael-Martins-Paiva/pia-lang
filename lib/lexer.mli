type error = {
  code : string;
  message : string;
  span : Span.t;
}

exception Lexer_error of error

val lex : file:string -> string -> Token.t list
val lex_or_diagnostic : file:string -> string -> (Token.t list, Diagnostic.t list) result
