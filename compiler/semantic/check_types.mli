type tyvar = { id : int; name : string; mutable link : ty option }

and ty =
  | TUnit
  | TBool
  | TInt
  | TFloat
  | TStr
  | TBytes
  | TList of ty
  | TTuple of ty list
  | TOption of ty
  | TResult of ty * ty
  | TNamed of string * ty list
  | TFun of ty list * ty
  | TFunNamed of (string * ty * Ast.expression option) list * ty
  | TVar of tyvar
  | TError

val fresh_var : unit -> ty
val fresh_named_var : string -> ty
val prune : ty -> ty
val occurs : tyvar -> ty -> bool
val unify : ty -> ty -> unit
val type_mismatch : ty -> ty -> unit
val type_name : ty -> string
val substitute_type : (string * ty) list -> ty -> ty
val replacements : 'a list -> 'b list -> ('a * 'b) list
val instantiate : string list -> ty list -> ty -> ty
val fresh_type_args : 'a list -> ty list
val begin_expression_types : unit -> unit
val record_expression_type : Ast.expression -> ty -> unit
val expression_type : Ast.expression -> ty option
val clear_expression_types : unit -> unit

type aliases = {
  names : (string, string) Hashtbl.t;
  type_names : (string, string) Hashtbl.t;
}

val aliases : unit -> aliases
val int_of_literal : string -> int64
val render_integer_literal : string -> string
val float_of_literal : string -> float
val literal_type : Ast.literal -> ty * Ast.expression
val render_type : Ast.type_expr -> string
val checked_type_name : ty -> string
val checked_type_to_ast : ty -> Ast.type_expr
