let rec expand_or_pattern pattern =
  match pattern with
  | Ast.AnyPattern | Ast.LiteralPattern _ | Ast.VariablePattern _
  | Ast.RestPattern _ ->
      [ pattern ]
  | Ast.OrPattern (left, right) ->
      expand_or_pattern left @ expand_or_pattern right
  | Ast.ConstructorPattern (name, nested) ->
      let choices = cartesian (List.map expand_or_pattern nested) in
      List.map (fun nested -> Ast.ConstructorPattern (name, nested)) choices
  | Ast.ConstructorNamedPattern (name, named) ->
      let fields = List.map fst named in
      let choices =
        cartesian (List.map (fun (_, nested) -> expand_or_pattern nested) named)
      in
      List.map
        (fun nested ->
          Ast.ConstructorNamedPattern (name, List.combine fields nested))
        choices
  | Ast.ListPattern nested ->
      let choices = cartesian (List.map expand_or_pattern nested) in
      List.map (fun nested -> Ast.ListPattern nested) choices
  | Ast.TuplePattern nested ->
      let choices = cartesian (List.map expand_or_pattern nested) in
      List.map (fun nested -> Ast.TuplePattern nested) choices

and cartesian choices =
  match choices with
  | [] -> [ [] ]
  | current :: rest ->
      let rest_choices = cartesian rest in
      List.concat_map
        (fun choice -> List.map (fun tail -> choice :: tail) rest_choices)
        current

let rec list_to_or patterns =
  match patterns with
  | [] -> Ast.AnyPattern
  | [ single ] -> single
  | first :: rest -> Ast.OrPattern (first, list_to_or rest)

let check_pattern_arity name expected actual =
  if expected <> actual then
    Check_error.fail ~code:"E_MATCH_PATTERN_ARITY"
      ~message:
        ("constructor `" ^ name ^ "` expects " ^ string_of_int expected
       ^ " patterns, got " ^ string_of_int actual)
      ()

let rec list_pattern_to_cons items =
  match items with
  | [] -> Ast.ConstructorPattern ("[]", [])
  | [ Ast.RestPattern name ] -> Ast.VariablePattern name
  | first :: rest ->
      let rest_pattern =
        match rest with
        | [ Ast.RestPattern name ] -> Ast.VariablePattern name
        | _ -> list_pattern_to_cons rest
      in
      Ast.ConstructorPattern ("Cons", [ first; rest_pattern ])

let rec pattern_roots pattern =
  match pattern with
  | Ast.OrPattern (left, right) -> pattern_roots left @ pattern_roots right
  | other -> [ other ]

let constructor_short name =
  match String.rindex_opt name ':' with
  | None -> name
  | Some index -> String.sub name (index + 1) (String.length name - index - 1)
