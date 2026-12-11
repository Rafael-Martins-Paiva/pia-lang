type error = {
  code : string;
  message : string;
  span : Span.t;
}

exception Parse_error of error

val parse : file:string -> Token.t list -> Ast.module_
val parse_source : file:string -> string -> Ast.module_
val parse_or_diagnostic : file:string -> string -> (Ast.module_, Diagnostic.t list) result
