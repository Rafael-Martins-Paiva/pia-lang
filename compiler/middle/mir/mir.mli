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
  closure_params : (Ast.ident * Ast.type_expr * mir_expression option) list;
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
  | Errdefer of mir_statement list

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

val evaluation_order : Hir.expression -> event list
val closure_captures : Hir.closure_decl -> Ast.ident list

val closure_environment :
  ?dictionary_captures:Ast.ident list -> mir_closure_decl -> Ast.ident list

val of_hir_expression : Hir.expression -> mir_expression
val of_hir_statement : Hir.statement -> mir_statement
val of_hir_case : Hir.case -> mir_case
val of_hir_closure_decl : Hir.closure_decl -> mir_closure_decl
val to_hir_mir_expression : mir_expression -> Hir.expression
val to_hir_mir_statement : mir_statement -> Hir.statement
val to_hir_mir_case : mir_case -> Hir.case
val to_hir_mir_closure_decl : mir_closure_decl -> Hir.closure_decl
val optimize_expression : mir_expression -> mir_expression
val optimize_statement : mir_statement -> mir_statement
val optimize_block : mir_block -> mir_block
val optimize_case : mir_case -> mir_case

type inline_candidate = string list * mir_expression

val single_return_inline : string list -> mir_block -> inline_candidate option

val inline_named_calls :
  current_module:string ->
  (string * inline_candidate) list ->
  mir_block ->
  mir_block

val inline_named_expression :
  current_module:string ->
  (string * inline_candidate) list ->
  mir_expression ->
  mir_expression

val inline_named_case :
  current_module:string ->
  (string * inline_candidate) list ->
  mir_case ->
  mir_case

val ssa_rename_block : mir_block -> mir_block
val ssa_rename_expression : mir_expression -> mir_expression
val ssa_rename_statement : mir_statement -> mir_statement
val pure_expression : mir_expression -> bool
val eliminate_dead_code_statement : mir_statement -> mir_statement
val eliminate_dead_code : mir_block -> mir_block
val erase_expression_types : mir_expression -> mir_expression
val erase_case_types : mir_case -> mir_case
val erase_statement_types : mir_statement -> mir_statement
val erase_block_types : mir_block -> mir_block
val monomorphization_keys : mir_block -> string list

type call_instantiation = {
  callee : string;
  argument_types : Check_types.ty list;
}

val call_instantiations : mir_block -> call_instantiation list
val function_value_instantiations : mir_block -> call_instantiation list
val aliased_function_values : mir_block -> (string * Check_types.ty list) list

val rewrite_aliased_function_values :
  (string -> Check_types.ty list -> string option) -> mir_block -> mir_block

val rewrite_calls :
  (string -> Check_types.ty list -> string option) -> mir_block -> mir_block

val rewrite_expression :
  (string -> Check_types.ty list -> string option) ->
  mir_expression ->
  mir_expression

val rewrite_statement :
  (string -> Check_types.ty list -> string option) ->
  mir_statement ->
  mir_statement

val rewrite_function_values :
  (string -> Check_types.ty list -> string option) -> mir_block -> mir_block

val rewrite_function_value_expression :
  (string -> Check_types.ty list -> string option) ->
  mir_expression ->
  mir_expression

val rewrite_function_value_statement :
  (string -> Check_types.ty list -> string option) ->
  mir_statement ->
  mir_statement

val monomorphization_keys_expression : mir_expression -> string list

val convert_closure :
  ?dictionary_captures:Ast.ident list ->
  ?mono_resolver:(string -> Check_types.ty list -> string option) ->
  Hir.closure_decl ->
  converted_closure

val converted_environment : converted_closure -> Ast.ident list
val to_hir_converted_closure : converted_closure -> Hir.closure_decl
val lower_expression : Hir.expression -> mir_expression
val lower_statement : Hir.statement -> mir_statement
val lower_case : Hir.case -> mir_case
val lower_cases : Hir.case list -> mir_case list
val lower_closure : Hir.closure_decl -> mir_closure_decl
val lower_block : Hir.statement list -> mir_block
