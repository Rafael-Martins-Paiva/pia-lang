type tyvar = { id : int; name : string; mutable link : ty option }

and generic_fun = {
  generic_params : string list;
  generic_constraints : (string * string list) list;
  generic_constraint_args : (string * string * ty list) list;
  generic_named_params : (string * ty * Ast.expression option) list;
  generic_return : ty;
}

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
  | TFunGeneric of generic_fun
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

type label = LPlain | LSecret | LUntrusted | LTenant | LTrusted

val label_of_name : string -> label option
val is_ifc_label_name : string -> bool
val is_sink_type_name : string -> bool
val label_of_type : ty -> label * ty
val strip_labels : ty -> ty
val wrap_label : label -> ty -> ty
val join_labels : label -> label -> label
val apply_join_label : label -> ty -> ty
val labels_of_type : ty -> label list * ty
val wrap_labels : label list -> ty -> ty
val join_label_sets : label list -> label list -> label list
val apply_join_labels : label list -> ty -> ty
val contains_label : label -> ty -> bool
val contains_ifc_label : ty -> bool
val contains_confidential : ty -> bool
val replacements : 'a list -> 'b list -> ('a * 'b) list
val instantiate : string list -> ty list -> ty -> ty
val fresh_type_args : 'a list -> ty list
val freshen_generic_type : generic_fun -> generic_fun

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
val type_expr_projections : Ast.type_expr -> (string * string) list
val checked_type_name : ty -> string
val checked_type_to_ast : ty -> Ast.type_expr
