type mir_expression = {
  type_ : Check_types.ty option;
  node : mir_expression_node;
}

and mir_expression_node =
  | Literal of Ast.literal
  | Variable of Ast.ident
  | Constructor of Ast.ident
  | ConstructorValue of Ast.ident
  | List of mir_expression list
  | MapLiteral of (mir_expression * mir_expression) list
  | SetLiteral of mir_expression list
  | ArrayLiteral of mir_expression list
  | Tuple of mir_expression list
  | Call of mir_expression * mir_argument list
  | CallIndirect of mir_expression * mir_argument list
  | Closure of mir_closure_decl
  | Field of mir_expression * Ast.ident
  | Binary of Ast.binary_op * mir_expression * mir_expression
  | Unary of Ast.unary_op * mir_expression
  | Conditional of mir_expression * mir_expression * mir_expression
  | Match of mir_expression * mir_case list
  | Raise of mir_expression
  | Try of mir_statement list * mir_case list
  | TryFinally of mir_statement list * mir_case list * mir_statement list
  | FString of mir_fstring_part list
  | Index of mir_expression * mir_expression

and mir_argument = { name : Ast.ident option; value : mir_expression }
and mir_fstring_part = FLiteral of string | FExpression of mir_expression

and mir_case = {
  pattern : Ast.pattern;
  guard : mir_expression option;
  body : mir_statement list;
  span : Span.t option;
}

and mir_closure_decl = {
  closure_type_params : Ast.ident list;
  closure_type_constraints : (Ast.ident * Ast.ident list) list;
  closure_type_constraint_args :
    (Ast.ident * Ast.ident * Check_types.ty list) list;
  closure_params : (Ast.ident * Ast.type_expr * mir_expression option) list;
  closure_mutable_params : Ast.ident list;
  closure_return : Ast.type_expr option;
  closure_body : mir_statement list;
  closure_captures : Ast.ident list;
}

and mir_phi = { phi_target : Ast.ident; phi_inputs : (string * Ast.ident) list }

and mir_statement =
  | Expr of mir_expression
  | Phi of mir_phi
  | Let of mir_let_decl
  | Assign of Ast.ident * mir_expression * Span.t option
  | FieldAssign of Ast.ident * Ast.ident * mir_expression * Span.t option
  | NestedFieldAssign of
      Ast.ident * Ast.ident list * mir_expression * Span.t option
  | IndexAssign of Ast.ident * mir_expression * mir_expression * Span.t option
  | Return of mir_expression option * Span.t option
  | If of mir_if_stmt
  | While of mir_expression * mir_statement list * Span.t option
  | For of Ast.ident * mir_expression * mir_statement list * Span.t option
  | With of
      (Ast.ident * Ast.type_expr) list * mir_statement list * Span.t option
  | Borrow of
      Ast.ident * bool * Ast.ident option * mir_statement list * Span.t option
  | SpawnScope of mir_statement list * Span.t option
  | Select of mir_select_case list * Span.t option
  | Errdefer of mir_statement list
  | Break
  | Continue

and mir_select_case = {
  select_kind : Ast.select_kind;
  select_name : Ast.ident option;
  select_expr : mir_expression option;
  select_body : mir_statement list;
  select_span : Span.t option;
}

and mir_let_decl = {
  let_name : Ast.ident;
  let_type : Ast.type_expr option;
  let_value : mir_expression;
  let_mutable : bool;
  let_recursive : bool;
  let_span : Span.t option;
}

and mir_if_stmt = {
  condition : mir_expression;
  then_body : mir_statement list;
  elifs : (mir_expression * mir_statement list) list;
  else_body : mir_statement list option;
  if_span : Span.t option;
}

type mir_block = mir_statement list

type expression = mir_expression
and statement = mir_statement
and case = mir_case
and closure_decl = mir_closure_decl
and block = mir_block

type converted_param = { name : Ast.ident; default : mir_expression option }

type converted_closure = {
  params : converted_param list;
  body : mir_block;
  environment : Ast.ident list;
  type_params : Ast.ident list;
  type_constraints : (Ast.ident * Ast.ident list) list;
  type_constraint_args : (Ast.ident * Ast.ident * Check_types.ty list) list;
}

type event =
  | Expression_value
  | List_item
  | Tuple_item
  | Call_callee
  | Call_argument
  | Closure_default
  | Closure_body
  | Field_value
  | Binary_left
  | Binary_right
  | Unary_operand
  | Conditional_condition
  | Conditional_then
  | Conditional_else
  | Match_scrutinee
  | Match_guard
  | Match_body
  | Exception_value
  | Try_body
  | Try_guard
  | Try_case
  | Finalizer
  | FString_expression
  | Index_collection
  | Index_value

let bool_literal value : mir_expression =
  { type_ = None; node = Literal (Ast.BoolLiteral value) }

let temp_let name value let_mutable : mir_statement =
  Let
    {
      let_name = name;
      let_type = None;
      let_value = value;
      let_mutable;
      let_recursive = false;
      let_span = None;
    }

let mir_var name : mir_expression = { type_ = None; node = Variable name }

let mir_int_literal value : mir_expression =
  { type_ = None; node = Literal (Ast.IntLiteral value) }

let mir_binary operator left right : mir_expression =
  { type_ = None; node = Binary (operator, left, right) }

let mir_call callee arguments : mir_expression =
  { type_ = None; node = Call (callee, arguments) }

let mir_index collection index : mir_expression =
  { type_ = None; node = Index (collection, index) }
