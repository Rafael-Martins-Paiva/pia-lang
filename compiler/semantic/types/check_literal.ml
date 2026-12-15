open Check_types

let int_of_literal raw =
  let cleaned = String.concat "" (String.split_on_char '_' raw) in
  match Int64.of_string_opt cleaned with
  | Some value -> value
  | None ->
      Check_error.fail ~code:"E_LEX_BAD_NUMBER"
        ~message:("integer literal out of range or malformed: `" ^ raw ^ "`")
        ()

let render_integer_literal raw = Int64.to_string (int_of_literal raw) ^ "LL"

let float_of_literal raw =
  let cleaned = String.concat "" (String.split_on_char '_' raw) in
  match float_of_string_opt cleaned with
  | Some value ->
      if not (Float.is_finite value) then
        Check_error.fail ~code:"E_LEX_BAD_NUMBER"
          ~message:("float literal out of range or malformed: `" ^ raw ^ "`")
          ();
      value
  | None ->
      Check_error.fail ~code:"E_LEX_BAD_NUMBER"
        ~message:("malformed float literal `" ^ raw ^ "`")
        ()

let check = function
  | Ast.BoolLiteral value -> (TBool, Ast.Literal (Ast.BoolLiteral value))
  | Ast.IntLiteral raw ->
      ignore (int_of_literal raw);
      (TInt, Ast.Literal (Ast.IntLiteral raw))
  | Ast.FloatLiteral raw ->
      ignore (float_of_literal raw);
      (TFloat, Ast.Literal (Ast.FloatLiteral raw))
  | Ast.StringLiteral value -> (TStr, Ast.Literal (Ast.StringLiteral value))
  | Ast.BytesLiteral value -> (TBytes, Ast.Literal (Ast.BytesLiteral value))
  | Ast.UnitLiteral -> (TUnit, Ast.Literal Ast.UnitLiteral)
