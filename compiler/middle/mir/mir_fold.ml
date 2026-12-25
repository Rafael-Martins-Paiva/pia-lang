open Mir_types

let int_literal_value = function
  | Literal (Ast.IntLiteral raw) -> Int64.of_string_opt raw
  | _ -> None

let checked_add_int64 a b =
  if
    (b > 0L && a > Int64.sub Int64.max_int b)
    || (b < 0L && a < Int64.sub Int64.min_int b)
  then None
  else Some (Int64.add a b)

let checked_sub_int64 a b =
  if
    (b < 0L && a > Int64.add Int64.max_int b)
    || (b > 0L && a < Int64.add Int64.min_int b)
  then None
  else Some (Int64.sub a b)

let checked_mul_int64 a b =
  if a = 0L || b = 0L then Some 0L
  else if a = 1L then Some b
  else if b = 1L then Some a
  else if a = -1L then if b = Int64.min_int then None else Some (Int64.neg b)
  else if b = -1L then if a = Int64.min_int then None else Some (Int64.neg a)
  else if a = Int64.min_int || b = Int64.min_int then None
  else
    let result = Int64.mul a b in
    if Int64.div result a <> b then None else Some result

let fold_int_result type_ value : mir_expression =
  { type_; node = Literal (Ast.IntLiteral (Int64.to_string value)) }

let fold_bool_result type_ value : mir_expression =
  { type_; node = Literal (Ast.BoolLiteral value) }

let with_type_of expression folded =
  match expression.type_ with
  | Some _ -> { folded with type_ = expression.type_ }
  | None -> folded

let fold_expression (expression : mir_expression) : mir_expression =
  match expression.node with
  | Binary (Ast.And, left, right) -> (
      match left.node with
      | Literal (Ast.BoolLiteral true) -> with_type_of expression right
      | Literal (Ast.BoolLiteral false) ->
          fold_bool_result expression.type_ false
      | _ -> expression)
  | Binary (Ast.Or, left, right) -> (
      match left.node with
      | Literal (Ast.BoolLiteral true) -> fold_bool_result expression.type_ true
      | Literal (Ast.BoolLiteral false) -> with_type_of expression right
      | _ -> expression)
  | Binary (operator, left, right) -> (
      match (int_literal_value left.node, int_literal_value right.node) with
      | Some a, Some b -> (
          match operator with
          | Ast.Add -> (
              match checked_add_int64 a b with
              | Some value -> fold_int_result expression.type_ value
              | None -> expression)
          | Ast.Subtract -> (
              match checked_sub_int64 a b with
              | Some value -> fold_int_result expression.type_ value
              | None -> expression)
          | Ast.Multiply -> (
              match checked_mul_int64 a b with
              | Some value -> fold_int_result expression.type_ value
              | None -> expression)
          | Ast.Equal -> fold_bool_result expression.type_ (Int64.equal a b)
          | Ast.NotEqual ->
              fold_bool_result expression.type_ (Int64.compare a b <> 0)
          | Ast.Less -> fold_bool_result expression.type_ (Int64.compare a b < 0)
          | Ast.LessEqual ->
              fold_bool_result expression.type_ (Int64.compare a b <= 0)
          | Ast.Greater ->
              fold_bool_result expression.type_ (Int64.compare a b > 0)
          | Ast.GreaterEqual ->
              fold_bool_result expression.type_ (Int64.compare a b >= 0)
          | Ast.Divide | Ast.Modulo | Ast.And | Ast.Or | Ast.In | Ast.BitAnd
          | Ast.BitOr | Ast.BitXor | Ast.Shl | Ast.Shr ->
              expression)
      | _ -> (
          match (left.node, right.node) with
          | Literal (Ast.BoolLiteral a), Literal (Ast.BoolLiteral b) -> (
              match operator with
              | Ast.Equal -> fold_bool_result expression.type_ (a = b)
              | Ast.NotEqual -> fold_bool_result expression.type_ (a <> b)
              | _ -> expression)
          | _ -> expression))
  | Unary (Ast.Not, operand) -> (
      match operand.node with
      | Literal (Ast.BoolLiteral value) ->
          fold_bool_result expression.type_ (not value)
      | _ -> expression)
  | Unary (Ast.Negate, operand) -> (
      match int_literal_value operand.node with
      | Some value when value <> Int64.min_int ->
          fold_int_result expression.type_ (Int64.neg value)
      | _ -> expression)
  | Conditional (condition, then_value, else_value) -> (
      match condition.node with
      | Literal (Ast.BoolLiteral true) -> with_type_of expression then_value
      | Literal (Ast.BoolLiteral false) -> with_type_of expression else_value
      | _ -> expression)
  | _ -> expression
