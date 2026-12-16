module type S = sig
  type state

  val fail : code:string -> message:string -> Span.t -> 'a
  val current_span : state -> Span.t
  val check_op : state -> string -> bool
  val advance : state -> Token.t
  val match_op : state -> string -> bool
  val match_keyword : state -> string -> bool
  val match_indent : state -> bool
  val expect_op : state -> string -> unit
  val expect_type_ident : state -> string -> string
  val expect_ident : state -> string -> string
  val skip_newlines : state -> unit
  val get_position : state -> int
  val set_position : state -> int -> unit
  val fresh_elided_lifetime : state -> string
end

module Make : functor (P : S) -> sig
  val fail : code:string -> message:string -> Span.t -> 'a
  val current_span : P.state -> Span.t
  val check_op : P.state -> string -> bool
  val advance : P.state -> Token.t
  val match_op : P.state -> string -> bool
  val match_keyword : P.state -> string -> bool
  val match_indent : P.state -> bool
  val expect_op : P.state -> string -> unit
  val expect_type_ident : P.state -> string -> string
  val skip_newlines : P.state -> unit
  val get_position : P.state -> int
  val set_position : P.state -> int -> unit
  val parse_type : P.state -> Ast.type_expr
  val parse_type_args : P.state -> Ast.type_expr list

  val parse_type_params_with_constraints :
    P.state -> (string * (string * Ast.type_expr list) list) list

  val parse_type_params : P.state -> string list

  val add_type_param_constraint :
    ('a * 'b list) list -> 'a -> 'b -> ('a * 'b list) list

  val parse_where_constraints :
    P.state ->
    (string * string list) list ->
    (string * string * Ast.type_expr list) list ->
    (string * string list) list * (string * string * Ast.type_expr list) list

  val parse_trait_type_params : P.state -> string list
end
