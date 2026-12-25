type ident = string
type attribute = { name : ident; payload : string list; span : Span.t option }

type type_expr =
  | Unit
  | Bool
  | Int
  | Float
  | Str
  | Bytes
  | Named of ident
  | TypeProjection of ident * ident * type_expr list
  | Apply of ident * type_expr list
  | ListOf of type_expr
  | OptionOf of type_expr
  | ResultOf of type_expr * type_expr
  | TupleOf of type_expr list
  | FunctionOf of type_expr list * type_expr

type literal =
  | BoolLiteral of bool
  | IntLiteral of string
  | FloatLiteral of string
  | StringLiteral of string
  | BytesLiteral of string
  | CharLiteral of int
  | UnitLiteral

type pattern =
  | AnyPattern
  | VariablePattern of ident
  | LiteralPattern of literal
  | ConstructorPattern of ident * pattern list
  | ConstructorNamedPattern of ident * (ident * pattern) list
  | TuplePattern of pattern list
  | ListPattern of pattern list
  | RestPattern of ident
  | OrPattern of pattern * pattern

and fstring_part = FLiteral of string | FExpression of expression

and closure_decl = {
  closure_type_params : ident list;
  closure_type_param_constraints : (ident * ident list) list;
  closure_type_param_constraint_args : (ident * ident * type_expr list) list;
  closure_params : (ident * type_expr * expression option) list;
  closure_mutable_params : ident list;
  closure_return : type_expr option;
  closure_body : statement list;
  closure_captures : ident list;
}

and expression =
  | Literal of literal
  | Variable of ident
  | Constructor of ident
  | ConstructorValue of ident
  | List of expression list
  | MapLiteral of (expression * expression) list
  | SetLiteral of expression list
  | ArrayLiteral of expression list
  | Tuple of expression list
  | Call of expression * argument list
  | CallIndirect of expression * argument list
  | Closure of closure_decl
  | Field of expression * ident
  | Binary of binary_op * expression * expression
  | Unary of unary_op * expression
  | Conditional of expression * expression * expression
  | Match of expression * case list
  | Raise of expression
  | Try of statement list * case list
  | TryFinally of statement list * case list * statement list
  | FString of fstring_part list
  | Index of expression * expression
  | Propagate of expression

and argument = { name : ident option; value : expression }

and binary_op =
  | Add
  | Subtract
  | Multiply
  | Divide
  | Modulo
  | Equal
  | NotEqual
  | Less
  | LessEqual
  | Greater
  | GreaterEqual
  | And
  | Or
  | In
  | BitAnd
  | BitOr
  | BitXor
  | Shl
  | Shr

and unary_op = Negate | Not | BitNot

and case = {
  pattern : pattern;
  guard : expression option;
  body : statement list;
  span : Span.t option;
}

and statement =
  | Expr of expression
  | Let of let_decl
  | Assign of ident * expression * Span.t option
  | FieldAssign of ident * ident * expression * Span.t option
  | NestedFieldAssign of ident * ident list * expression * Span.t option
  | IndexAssign of ident * expression * expression * Span.t option
  | Return of expression option * Span.t option
  | If of if_stmt
  | While of expression * statement list * Span.t option
  | For of ident * expression * statement list * Span.t option
  | With of (ident * type_expr) list * statement list * Span.t option
  | Borrow of ident * bool * ident option * statement list * Span.t option
  | SpawnScope of statement list * Span.t option
  | Select of select_case list * Span.t option
  | Errdefer of statement list
  | Break
  | Continue

and select_kind = RecvCase | AwaitCase | ReadableCase | DefaultCase

and select_case = {
  select_kind : select_kind;
  select_name : ident option;
  select_expr : expression option;
  select_body : statement list;
  select_span : Span.t option;
}

and let_decl = {
  let_name : ident;
  let_type : type_expr option;
  let_value : expression;
  let_mutable : bool;
  let_recursive : bool;
  let_span : Span.t option;
}

and if_stmt = {
  condition : expression;
  then_body : statement list;
  elifs : (expression * statement list) list;
  else_body : statement list option;
  if_span : Span.t option;
}

type field = {
  name : ident;
  type_expr : type_expr;
  default : expression option;
  span : Span.t option;
}

type parameter = {
  name : ident;
  type_expr : type_expr;
  default : expression option;
  span : Span.t option;
}

type function_decl = {
  name : ident;
  type_params : ident list;
  type_param_constraints : (ident * ident list) list;
  type_param_constraint_args : (ident * ident * type_expr list) list;
  params : parameter list;
  return_type : type_expr option;
  attributes : attribute list;
  body : statement list;
  span : Span.t option;
}

type record_decl = {
  name : ident;
  type_params : ident list;
  type_param_constraints : (ident * ident list) list;
  type_param_constraint_args : (ident * ident * type_expr list) list;
  attributes : attribute list;
  fields : field list;
  span : Span.t option;
}

type enum_case = {
  name : ident;
  payload : type_expr list;
  payload_names : ident list;
  span : Span.t option;
}

type enum_decl = {
  name : ident;
  type_params : ident list;
  type_param_constraints : (ident * ident list) list;
  type_param_constraint_args : (ident * ident * type_expr list) list;
  attributes : attribute list;
  cases : enum_case list;
  span : Span.t option;
}

type trait_method_decl = {
  name : ident;
  type_params : ident list;
  type_param_constraints : (ident * ident list) list;
  type_param_constraint_args : (ident * ident * type_expr list) list;
  params : parameter list;
  return_type : type_expr option;
  default_body : statement list option;
  span : Span.t option;
}

type associated_type_decl = {
  name : ident;
  type_params : ident list;
  default : type_expr option;
}

type trait_decl = {
  name : ident;
  type_params : ident list;
  supertraits : type_expr list;
  attributes : attribute list;
  associated_types : associated_type_decl list;
  methods : trait_method_decl list;
  span : Span.t option;
}

type trait_impl_decl = {
  type_params : ident list;
  type_param_constraints : (ident * ident list) list;
  type_param_constraint_args : (ident * ident * type_expr list) list;
  trait_name : ident;
  trait_type_args : type_expr list;
  target : type_expr;
  attributes : attribute list;
  associated_types : (ident * ident list * type_expr) list;
  methods : function_decl list;
  span : Span.t option;
}

type value_decl = {
  name : ident;
  type_expr : type_expr option;
  value : expression;
  attributes : attribute list;
  span : Span.t option;
}

type exception_decl = {
  name : ident;
  type_params : ident list;
  payload : type_expr list;
  payload_names : ident list;
  attributes : attribute list;
  span : Span.t option;
}

type import_decl = {
  module_name : ident;
  name : ident;
  alias : ident option;
  span : Span.t option;
}

type type_alias_decl = {
  name : ident;
  type_params : ident list;
  target : type_expr;
  attributes : attribute list;
  span : Span.t option;
}

type item =
  | Function of function_decl
  | Record of record_decl
  | Enum of enum_decl
  | Opaque of record_decl
  | Value of value_decl
  | Exception of exception_decl
  | TypeAlias of type_alias_decl
  | Trait of trait_decl
  | TraitImpl of trait_impl_decl
  | Import of import_decl
  | Submodule of module_

and module_ = {
  name : ident option;
  attributes : attribute list;
  items : item list;
  span : Span.t option;
}

(* Expression spans, recorded by the parser for the outermost
   expression of let/assign/return/while/for statements and
   consulted by the checker to anchor diagnostics inside those
   values. Expressions are bare variant trees (no span field);
   the table is keyed by physical identity, valid while the AST
   is alive during checking. *)
let expression_spans : (int, Span.t) Hashtbl.t = Hashtbl.create 1024

let expression_key expression : int =
  (* Physical identity via the object address as an int. Registration
     happens after the parser promotes the finished AST to the major
     heap (see Parser.parse), whose objects do not move, and the
     table is cleared per compilation, so keys stay valid for the
     checking phase that consumes them. *)
  Obj.magic (Obj.repr expression)

let register_expression_span expression span =
  if Hashtbl.length expression_spans > 200000 then
    Hashtbl.clear expression_spans;
  Hashtbl.replace expression_spans (expression_key expression) span

let span_of_expression expression =
  Hashtbl.find_opt expression_spans (expression_key expression)

let clear_expression_spans () = Hashtbl.clear expression_spans
