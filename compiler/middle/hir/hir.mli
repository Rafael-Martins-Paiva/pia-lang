type expression = { type_ : Check_types.ty option; node : expression_node }

and expression_node =
  | Literal of Ast.literal
  | Variable of Ast.ident
  | Constructor of Ast.ident
  | ConstructorValue of Ast.ident
  | List of expression list
  | MapLiteral of (expression * expression) list
  | SetLiteral of expression list
  | ArrayLiteral of expression list
  | Tuple of expression list
  | Call of expression * argument list
  | CallIndirect of expression * argument list
  | Closure of closure_decl
  | Field of expression * Ast.ident
  | Binary of Ast.binary_op * expression * expression
  | Unary of Ast.unary_op * expression
  | Conditional of expression * expression * expression
  | Match of expression * case list
  | Raise of expression
  | Try of statement list * case list
  | TryFinally of statement list * case list * statement list
  | FString of fstring_part list
  | Index of expression * expression

and argument = { name : Ast.ident option; value : expression }
and fstring_part = FLiteral of string | FExpression of expression

and case = {
  pattern : Ast.pattern;
  guard : expression option;
  body : statement list;
  span : Span.t option;
}

and closure_decl = {
  closure_type_params : Ast.ident list;
  closure_type_constraints : (Ast.ident * Ast.ident list) list;
  closure_type_constraint_args :
    (Ast.ident * Ast.ident * Check_types.ty list) list;
  closure_params : (Ast.ident * Ast.type_expr * expression option) list;
  closure_mutable_params : Ast.ident list;
  closure_return : Ast.type_expr option;
  closure_body : statement list;
  closure_captures : Ast.ident list;
}

and statement =
  | Expr of expression
  | Let of let_decl
  | Assign of Ast.ident * expression * Span.t option
  | FieldAssign of Ast.ident * Ast.ident * expression * Span.t option
  | NestedFieldAssign of Ast.ident * Ast.ident list * expression * Span.t option
  | IndexAssign of Ast.ident * expression * expression * Span.t option
  | Return of expression option * Span.t option
  | If of if_stmt
  | While of expression * statement list * Span.t option
  | For of Ast.ident * expression * statement list * Span.t option
  | With of (Ast.ident * Ast.type_expr) list * statement list * Span.t option
  | Borrow of
      Ast.ident * bool * Ast.ident option * statement list * Span.t option
  | SpawnScope of statement list * Span.t option
  | Select of select_case list * Span.t option
  | Errdefer of statement list
  | Break
  | Continue

and select_case = {
  select_kind : Ast.select_kind;
  select_name : Ast.ident option;
  select_expr : expression option;
  select_body : statement list;
  select_span : Span.t option;
}

and let_decl = {
  let_name : Ast.ident;
  let_type : Ast.type_expr option;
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

val lower : Ast.expression -> expression
val lower_with_type : Check_types.ty -> Ast.expression -> expression
val lower_statement : Ast.statement -> statement
val lower_case : Ast.case -> case
val lower_closure : Ast.closure_decl -> closure_decl
val to_ast : expression -> Ast.expression
val to_ast_statement : statement -> Ast.statement
val to_ast_case : case -> Ast.case
val to_ast_closure : closure_decl -> Ast.closure_decl
val roundtrip : Ast.expression -> Ast.expression
val roundtrip_statement : Ast.statement -> Ast.statement
val roundtrip_block : Ast.statement list -> Ast.statement list
val type_of : expression -> Check_types.ty option
