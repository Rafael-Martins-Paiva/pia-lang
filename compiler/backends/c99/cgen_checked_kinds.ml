let find_in table name =
  if Hashtbl.mem table name then Some (Hashtbl.find table name) else None

let rec pattern_bound_names pattern accumulated =
  match pattern with
  | Ast.AnyPattern | Ast.LiteralPattern _ -> accumulated
  | Ast.VariablePattern name -> name :: accumulated
  | Ast.RestPattern name -> name :: accumulated
  | Ast.ConstructorPattern (_, nested) ->
      List.fold_left
        (fun accumulated pattern -> pattern_bound_names pattern accumulated)
        accumulated nested
  | Ast.ConstructorNamedPattern (_, named) ->
      List.fold_left
        (fun accumulated (_, pattern) ->
          pattern_bound_names pattern accumulated)
        accumulated named
  | Ast.TuplePattern nested | Ast.ListPattern nested ->
      List.fold_left
        (fun accumulated pattern -> pattern_bound_names pattern accumulated)
        accumulated nested
  | Ast.OrPattern (left, right) ->
      pattern_bound_names left (pattern_bound_names right accumulated)

let rec drop_checked count items =
  if count <= 0 then items
  else match items with [] -> [] | _ :: rest -> drop_checked (count - 1) rest

let checked_kind_dictionary_keys registry checked_modules =
  let keys = ref [] in
  let add_key kind key =
    if key <> "" && not (List.mem (kind, key) !keys) then
      keys := (kind, key) :: !keys
  in
  let rec scan_expression aliases expression =
    match expression with
    | Ast.Literal _ | Ast.Variable _ | Ast.Constructor _
    | Ast.ConstructorValue _ ->
        ()
    | Ast.List items | Ast.Tuple items | Ast.SetLiteral items
    | Ast.ArrayLiteral items ->
        List.iter (scan_expression aliases) items
    | Ast.MapLiteral entries ->
        List.iter
          (fun (k, v) ->
            scan_expression aliases k;
            scan_expression aliases v)
          entries
    | Ast.Call (callee, arguments) -> (
        scan_expression aliases callee;
        List.iter
          (fun (argument : Ast.argument) ->
            scan_expression aliases argument.value)
          arguments;
        match callee with
        | Ast.Variable name -> collect_checked_kind_call aliases name arguments
        | _ -> collect_literal_dictionary_args arguments)
    | Ast.CallIndirect (callee, arguments) -> (
        scan_expression aliases callee;
        List.iter
          (fun (argument : Ast.argument) ->
            scan_expression aliases argument.value)
          arguments;
        match callee with
        | Ast.Variable name -> collect_checked_kind_call aliases name arguments
        | _ -> collect_literal_dictionary_args arguments)
    | Ast.Closure closure ->
        let param_names =
          List.map (fun (name, _, _) -> name) closure.closure_params
        in
        let inner_aliases =
          List.fold_left
            (fun accumulated name -> List.remove_assoc name accumulated)
            aliases param_names
        in
        scan_block inner_aliases closure.closure_body
    | Ast.Field (record, _) -> scan_expression aliases record
    | Ast.Binary (_, left, right) ->
        scan_expression aliases left;
        scan_expression aliases right
    | Ast.Unary (_, operand) -> scan_expression aliases operand
    | Ast.Conditional (condition, then_value, else_value) ->
        scan_expression aliases condition;
        scan_expression aliases then_value;
        scan_expression aliases else_value
    | Ast.Match (scrutinee, cases) ->
        scan_expression aliases scrutinee;
        List.iter (scan_case aliases) cases
    | Ast.Raise expression -> scan_expression aliases expression
    | Ast.Try (body, cases) ->
        scan_block aliases body;
        List.iter (scan_case aliases) cases
    | Ast.TryFinally (body, cases, finalizer) ->
        scan_block aliases body;
        List.iter (scan_case aliases) cases;
        scan_block aliases finalizer
    | Ast.FString parts ->
        List.iter
          (fun part ->
            match part with
            | Ast.FLiteral _ -> ()
            | Ast.FExpression expression -> scan_expression aliases expression)
          parts
    | Ast.Index (collection, index) ->
        scan_expression aliases collection;
        scan_expression aliases index
    | Ast.Propagate expr -> scan_expression aliases expr
  and scan_case aliases (case : Ast.case) =
    (match case.guard with
    | None -> ()
    | Some guard -> scan_expression aliases guard);
    let bound = pattern_bound_names case.pattern [] in
    let inner_aliases =
      List.fold_left
        (fun accumulated name -> List.remove_assoc name accumulated)
        aliases bound
    in
    scan_block inner_aliases case.body
  and scan_statement aliases statement =
    match statement with
    | Ast.Expr expression -> scan_expression aliases expression
    | Ast.Let _ -> ()
    | Ast.Assign (_, value, _) -> scan_expression aliases value
    | Ast.FieldAssign (_, _, value, _) -> scan_expression aliases value
    | Ast.NestedFieldAssign (_, _, value, _) -> scan_expression aliases value
    | Ast.IndexAssign (_, index, value, _) ->
        scan_expression aliases index;
        scan_expression aliases value
    | Ast.Return (value, _) -> (
        match value with
        | None -> ()
        | Some expression -> scan_expression aliases expression)
    | Ast.If if_stmt -> (
        scan_expression aliases if_stmt.condition;
        scan_block aliases if_stmt.then_body;
        List.iter
          (fun (condition, body) ->
            scan_expression aliases condition;
            scan_block aliases body)
          if_stmt.elifs;
        match if_stmt.else_body with
        | None -> ()
        | Some body -> scan_block aliases body)
    | Ast.While (condition, body, _) ->
        scan_expression aliases condition;
        scan_block aliases body
    | Ast.For (name, collection, body, _) ->
        scan_expression aliases collection;
        let inner_aliases = List.remove_assoc name aliases in
        scan_block inner_aliases body
    | Ast.With (_, body, _) | Ast.Borrow (_, _, _, body, _)
    | Ast.SpawnScope (body, _) | Ast.Errdefer body ->
        scan_block aliases body
    | Ast.Break | Ast.Continue -> ()
    | Ast.Select (cases, _) ->
        List.iter
          (fun (case : Ast.select_case) ->
            Option.iter (scan_expression aliases) case.Ast.select_expr;
            scan_block aliases case.Ast.select_body)
          cases
  and scan_block aliases statements =
    match statements with
    | [] -> ()
    | statement :: rest -> (
        match statement with
        | Ast.Let let_decl ->
            scan_expression aliases let_decl.let_value;
            let source =
              match let_decl.let_value with
              | Ast.Variable name ->
                  let source =
                    match List.assoc_opt name aliases with
                    | Some source -> source
                    | None -> name
                  in
                  if find_in registry.Check_registry.functions source <> None then
                    Some source
                  else None
              | _ -> None
            in
            let aliases_for_rest =
              match source with
              | Some source ->
                  (let_decl.let_name, source)
                  :: List.remove_assoc let_decl.let_name aliases
              | None -> List.remove_assoc let_decl.let_name aliases
            in
            scan_block aliases_for_rest rest
        | _ ->
            scan_statement aliases statement;
            scan_block aliases rest)
  and collect_checked_kind_call aliases name arguments =
    (* Trait-method calls go through dispatch stubs, not registered
       functions: their trailing method-constraint dictionary arguments
       (after regular params and any receiver dictionary) carry the
       concrete kind keys the generated impl bodies consume. *)
    let collect_dispatch_call () =
      Hashtbl.iter
        (fun trait_key (trait : Check_registry.trait_info) ->
          List.iter
            (fun (trait_method : Check_registry.trait_method_info) ->
              let candidate_arg_sets =
                [ [] ]
                @ List.concat_map
                    (fun impl -> [ impl.Check_registry.impl_trait_type_args ])
                    (match
                       Hashtbl.find_opt registry.Check_registry.trait_impls
                         trait_key
                     with
                    | Some impls -> impls
                    | None -> [])
              in
              if
                List.exists
                  (fun type_args ->
                    Check_traits.trait_dispatch_name ~type_args trait_key
                      trait_method.trait_method_name
                    = name)
                  candidate_arg_sets
              then
                let kind_requirements =
                  List.concat_map
                    (fun (_, constraints) ->
                      List.filter
                        (fun cname ->
                          List.mem cname
                            Check_traits.known_type_constraints)
                        constraints)
                    trait_method.trait_method_type_constraints
                in
                let kind_count = List.length kind_requirements in
                let total_count = List.length arguments in
                if kind_count > 0 && total_count >= kind_count then
                  let suffix =
                    drop_checked (total_count - kind_count) arguments
                  in
                  List.iter2
                    (fun kind (argument : Ast.argument) ->
                      match argument.value with
                      | Ast.Literal (Ast.StringLiteral key) ->
                          add_key kind key
                      | _ -> ())
                    kind_requirements suffix)
            trait.trait_methods)
        registry.Check_registry.traits
    in
    collect_dispatch_call ();
    let source =
      match List.assoc_opt name aliases with
      | Some source -> source
      | None -> name
    in
    match find_in registry.Check_registry.functions source with
    | None ->
        (* Indirect calls (generic closures, trait dispatch callees
           handled above) carry dictionary arguments named
           __pia_dictionary; a string-literal key there is a concrete
           kind key for whichever kind the callee's constraint uses.
           Register it for every checked kind (extra entries are
           harmless dead dispatch bodies). *)
        List.iter
          (fun (argument : Ast.argument) ->
            if argument.Ast.name = Some "__pia_dictionary" then
              match argument.value with
              | Ast.Literal (Ast.StringLiteral key) ->
                  List.iter
                    (fun kind -> add_key kind key)
                    Check_traits.known_type_constraints
              | _ -> ())
          arguments
    | Some func ->
        let checked_requirements =
          Check_traits.checked_kind_dictionary_requirements func
        in
        let checked_count = List.length checked_requirements in
        let total_count = List.length arguments in
        let checked_args =
          drop_checked (total_count - checked_count) arguments
        in
        let checked_args =
          if total_count >= checked_count then checked_args else []
        in
        List.iter2
          (fun requirement (argument : Ast.argument) ->
            match argument.value with
            | Ast.Literal (Ast.StringLiteral key) ->
                add_key requirement.Check_registry.dictionary_trait_name key
            | _ -> ())
          checked_requirements checked_args
  and collect_literal_dictionary_args arguments =
    List.iter
      (fun (argument : Ast.argument) ->
        if argument.Ast.name = Some "__pia_dictionary" then
          match argument.value with
          | Ast.Literal (Ast.StringLiteral key) ->
              List.iter
                (fun kind -> add_key kind key)
                Check_traits.known_type_constraints
          | _ -> ())
      arguments
  in
  List.iter
    (fun checked_module ->
      List.iter
        (fun checked_function ->
          scan_block [] checked_function.Checker.checked_function_body)
        checked_module.Checker.checked_functions;
      List.iter
        (fun checked_value ->
          scan_expression [] checked_value.Checker.checked_value_expression)
        checked_module.Checker.checked_values)
    checked_modules;
  List.rev !keys
