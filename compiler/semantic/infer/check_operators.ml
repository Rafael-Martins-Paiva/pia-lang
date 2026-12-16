(* Operator checking (binary/unary/index/field) as a service functor
   over the inference context, following Check_patterns.Make: the
   recursive expression checker and the checked-kind dispatch are
   injected as services (S), breaking the old mutually recursive
   cluster inside check.ml without duplicating the context plumbing.
   The host module installs the services through reference cells so
   the functor can be instantiated before the recursive group. *)

module type S = sig
  val check_expression :
    Check_context.t ->
    Check_context.vars ->
    Ast.expression ->
    Check_types.ty * Ast.expression

  val checked_kind_dispatch :
    Check_context.t ->
    Check_types.ty ->
    string ->
    string ->
    Ast.expression list ->
    Check_types.ty ->
    (Check_types.ty * Ast.expression) option
end

module Make (S : S) = struct
  open Check_registry
  open Check_resolve
  open Check_traits
  open Check_types

let rec check_field (ctx : Check_context.t) record_type checked_record
    field_name =
  match prune record_type with
  | TNamed (name, [ inner ]) when String.starts_with ~prefix:"&" name ->
      let deref_call =
        Ast.Call
          ( Ast.Variable "__deref",
            [ { Ast.name = None; Ast.value = checked_record } ] )
      in
      check_field ctx inner deref_call field_name
  | TNamed (type_name, type_args) -> (
      match find_in ctx.registry.types type_name with
      | None ->
          fail ~code:"E_TYPE_FIELD_UNKNOWN"
            ~message:("unknown record type `" ^ type_name ^ "`")
            ()
      | Some type_info -> (
          match type_info.kind with
          | RecordType fields -> (
              match
                List.find_opt
                  (fun (field : field_info) -> field.field_name = field_name)
                  fields
              with
              | None ->
                  fail ~code:"E_TYPE_FIELD_UNKNOWN"
                    ~message:
                      ("unknown field `" ^ field_name ^ "` on `"
                     ^ type_info.type_short_name ^ "`")
                    ()
              | Some field ->
                  let substitution =
                    replacements type_info.type_params type_args
                  in
                  ( substitute_type substitution field.field_type,
                    Ast.Field (checked_record, field_name) ))
          | EnumType _ ->
              fail ~code:"E_TYPE_FIELD_UNKNOWN"
                ~message:
                  ("`" ^ type_info.type_short_name
                 ^ "` is an enum, not a record")
                ()))
  | TError -> (TError, Ast.Field (checked_record, field_name))
  | other ->
      fail ~code:"E_TYPE_FIELD_UNKNOWN"
        ~message:("field access on non-record type `" ^ type_name other ^ "`")
        ()


let check_binary (ctx : Check_context.t) vars operator
    left right =
  let check operand =
    S.check_expression ctx vars
      operand
  in
  let left_type, checked_left = check left in
  let short_circuit_snapshot =
    match operator with
    | Ast.And | Ast.Or -> Some (Check_context.linear_snapshot ctx)
    | _ -> None
  in
  let right_type, checked_right = check right in
  (match short_circuit_snapshot with
  | None -> ()
  | Some snapshot ->
      Check_context.linear_join ctx
        [ !(ctx.linear_frames); snapshot ]);
  let output checked_operator checked_left checked_right type_ =
    (type_, Ast.Binary (checked_operator, checked_left, checked_right))
  in
  let scheme_type_var type_ =
    match type_ with
    | TVar var ->
        List.exists
          (fun (scheme_var : tyvar) -> scheme_var.id = var.id)
          ctx.function_info.func_scheme_vars
    | _ -> false
  in
  let reject_scheme_var operation type_ =
    let type_ = prune type_ in
    if scheme_type_var type_ then
      match (type_, operation) with
      | TVar var, "ordering"
        when scheme_var_has_constraint ctx.function_info var "Ordered" ->
          ()
      | TVar var, "equality"
        when scheme_var_has_constraint ctx.function_info var "Eq" ->
          ()
      | TVar var, ("`+`" | "arithmetic")
        when scheme_var_has_constraint ctx.function_info var "Num" ->
          ()
      | _ ->
          fail ~code:"E_TYPE_MISMATCH"
            ~message:
              (operation
             ^ " requires a concrete supported operand type, not an \
                unconstrained type parameter")
            ()
  in
  match operator with
  | Ast.And | Ast.Or ->
      unify TBool left_type;
      unify TBool right_type;
      output operator checked_left checked_right TBool
  | Ast.Equal | Ast.NotEqual -> (
      reject_scheme_var "equality" left_type;
      unify left_type right_type;
      (* Equality borrows linear operands instead of moving them. *)
      let release_operand expression type_ =
        match expression with
        | Ast.Variable var_name ->
            Check_context.linear_release ctx var_name type_
        | _ -> ()
      in
      release_operand checked_left left_type;
      release_operand checked_right right_type;
      let method_name =
        match operator with Ast.Equal -> "equal" | _ -> "not_equal"
      in
      match
        S.checked_kind_dispatch ctx left_type "Eq" method_name
          [ checked_left; checked_right ]
          TBool
      with
      | Some result -> result
      | None -> output operator checked_left checked_right TBool)
  | Ast.Less | Ast.LessEqual | Ast.Greater | Ast.GreaterEqual -> (
      reject_scheme_var "ordering" left_type;
      unify left_type right_type;
      (match prune left_type with
      | TInt | TFloat | TStr | TBytes | TVar _ -> ()
      | _ ->
          fail ~code:"E_TYPE_MISMATCH"
            ~message:"ordering requires ordered operands" ());
      let method_name =
        match operator with
        | Ast.Less -> "less"
        | Ast.LessEqual -> "less_equal"
        | Ast.Greater -> "greater"
        | _ -> "greater_equal"
      in
      match
        S.checked_kind_dispatch ctx left_type "Ordered" method_name
          [ checked_left; checked_right ]
          TBool
      with
      | Some result -> result
      | None -> output operator checked_left checked_right TBool)
  | Ast.Add -> (
      reject_scheme_var "`+`" left_type;
      unify left_type right_type;
      match
        S.checked_kind_dispatch ctx left_type "Num" "add"
          [ checked_left; checked_right ]
          (prune left_type)
      with
      | Some result -> result
      | None -> (
          match prune left_type with
          | TInt | TFloat | TStr | TBytes | TList _ | TVar _ ->
              output operator checked_left checked_right (prune left_type)
          | TNamed ("map", _) | TNamed ("set", _) | TNamed ("array", _) ->
              output operator checked_left checked_right (prune left_type)
          | _ ->
              fail ~code:"E_TYPE_MISMATCH"
                ~message:
                  "`+` requires int, float, str, bytes, list, array, set, \
                   or map" ()))
  | Ast.Subtract | Ast.Multiply | Ast.Divide -> (
      reject_scheme_var "arithmetic" left_type;
      unify left_type right_type;
      (match prune left_type with
      | TInt | TFloat | TVar _ -> ()
      | _ ->
          fail ~code:"E_TYPE_MISMATCH"
            ~message:"arithmetic requires int or float" ());
      let method_name =
        match operator with
        | Ast.Subtract -> "subtract"
        | Ast.Multiply -> "multiply"
        | _ -> "divide"
      in
      match
        S.checked_kind_dispatch ctx left_type "Num" method_name
          [ checked_left; checked_right ]
          (prune left_type)
      with
      | Some result -> result
      | None -> output operator checked_left checked_right (prune left_type))
  | Ast.Modulo ->
      reject_scheme_var "modulo" left_type;
      unify TInt left_type;
      unify TInt right_type;
      output operator checked_left checked_right TInt
  | Ast.In -> (
      if scheme_type_var right_type then
        reject_scheme_var "membership" right_type;
      match prune right_type with
      | TList element ->
          unify left_type element;
          output operator checked_left checked_right TBool
      | TNamed ("set", [ element ]) | TNamed ("array", [ element ]) ->
          unify left_type element;
          output operator checked_left checked_right TBool
      | TNamed ("map", [ key; _ ]) ->
          unify left_type key;
          output operator checked_left checked_right TBool
      | TStr ->
          unify left_type TStr;
          output operator checked_left checked_right TBool
      | TVar _ ->
          unify right_type (TList left_type);
          output operator checked_left checked_right TBool
      | _ ->
          fail ~code:"E_TYPE_MISMATCH"
            ~message:"`in` requires list, str, array, set, or map" ())

let check_unary (ctx : Check_context.t) vars operator
    operand =
  let operand_type, checked_operand =
    S.check_expression ctx vars
      operand
  in
  match operator with
  | Ast.Not ->
      unify TBool operand_type;
      (TBool, Ast.Unary (operator, checked_operand))
  | Ast.Negate -> (
      let scheme_type_var =
        match operand_type with
        | TVar var ->
            List.exists
              (fun (scheme_var : tyvar) -> scheme_var.id = var.id)
              ctx.function_info.func_scheme_vars
        | _ -> false
      in
      (if scheme_type_var then
         match prune operand_type with
         | TVar var when scheme_var_has_constraint ctx.function_info var "Num" ->
             ()
         | _ ->
             fail ~code:"E_TYPE_MISMATCH"
               ~message:
                 "negation requires concrete numeric operand, not an \
                  unconstrained type parameter"
               ());
      (match prune operand_type with
      | TInt | TFloat | TVar _ -> ()
      | _ ->
          fail ~code:"E_TYPE_MISMATCH"
            ~message:"negation requires numeric operand" ());
      match
        S.checked_kind_dispatch ctx operand_type "Num" "negate"
          [ checked_operand ] (prune operand_type)
      with
      | Some result -> result
      | None -> (prune operand_type, Ast.Unary (operator, checked_operand)))

let check_index (ctx : Check_context.t) vars collection
    index =
  let collection_type, checked_collection =
    S.check_expression ctx vars
      collection
  in
  let collection_type, checked_collection =
    match prune collection_type with
    | TNamed (name, [ inner ]) when String.starts_with ~prefix:"&" name ->
        ( inner,
          Ast.Call
            ( Ast.Variable "__deref",
              [ { Ast.name = None; Ast.value = checked_collection } ] ) )
    | _ -> (collection_type, checked_collection)
  in
  let index_type, checked_index =
    S.check_expression ctx vars index
  in
  match prune collection_type with
  | TList element ->
      unify TInt index_type;
      (element, Ast.Index (checked_collection, checked_index))
  | TNamed ("array", [ element ]) ->
      unify TInt index_type;
      (element, Ast.Index (checked_collection, checked_index))
  | TNamed ("map", [ key; value ]) ->
      unify key index_type;
      (value, Ast.Index (checked_collection, checked_index))
  | TStr ->
      unify TInt index_type;
      (TStr, Ast.Index (checked_collection, checked_index))
  | TBytes ->
      unify TInt index_type;
      (TInt, Ast.Index (checked_collection, checked_index))
  | TVar _ ->
      unify TInt index_type;
      let element = fresh_var () in
      unify collection_type (TList element);
      (element, Ast.Index (checked_collection, checked_index))
  | _ ->
      fail ~code:"E_TYPE_MISMATCH"
        ~message:"indexing requires list, str, bytes, array, or map" ()

end
