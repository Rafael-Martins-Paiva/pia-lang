module Ast = Pia__Ast
module Hir = Pia__Hir
module Mir = Pia__Mir

let check name condition =
  if condition then print_endline ("ok - " ^ name)
  else (
    prerr_endline ("FAIL - " ^ name);
    exit 1)

let print_call value =
  Ast.Call
    ( Ast.Variable "print",
      [ { name = None; value = Ast.Literal (Ast.IntLiteral value) } ] )

let match_case : Ast.case =
  {
    pattern = Ast.ConstructorPattern ("Some", [ Ast.VariablePattern "value" ]);
    guard =
      Some
        (Ast.Binary
           (Ast.Greater, Ast.Variable "value", Ast.Literal (Ast.IntLiteral "0")));
    body = [ Ast.Expr (print_call "1"); Ast.Expr (Ast.Variable "value") ];
    span = None;
  }

let closure : Ast.closure_decl =
  {
    closure_params = [ ("x", Ast.Int, Some (Ast.Literal (Ast.IntLiteral "1"))) ];
    closure_return = Some Ast.Int;
    closure_body = [ Ast.Return (Some (Ast.Variable "x"), None) ];
    closure_captures = [];
  }

let expression_roundtrip name expression =
  let lowered = Hir.lower expression in
  check name (Mir.to_hir_mir_expression (Mir.lower_expression lowered) = lowered)

let rec index_of_event event events index =
  match events with
  | [] -> None
  | current :: rest ->
      if current = event then Some index
      else index_of_event event rest (index + 1)

let before earlier later events =
  match (index_of_event earlier events 0, index_of_event later events 0) with
  | Some left, Some right -> left < right
  | _ -> false

let has event events = index_of_event event events 0 <> None

let statement_roundtrip name statement =
  let lowered = Hir.lower_statement statement in
  check name (Mir.to_hir_mir_statement (Mir.lower_statement lowered) = lowered)

let () =
  let short_circuit_and =
    Ast.Binary (Ast.And, Ast.Variable "left", Ast.Variable "right")
  in
  let short_circuit_or =
    Ast.Binary (Ast.Or, Ast.Variable "left", Ast.Variable "right")
  in
  let lowered_and = Mir.lower_expression (Hir.lower short_circuit_and) in
  let lowered_or = Mir.lower_expression (Hir.lower short_circuit_or) in
  let conditional =
    Ast.Conditional (print_call "0", print_call "1", print_call "2")
  in
  let binary = Ast.Binary (Ast.Add, print_call "1", print_call "2") in
  let matching = Ast.Match (print_call "1", [ match_case ]) in
  let closure_expression = Ast.Closure closure in
  let exception_finalizer =
    Ast.TryFinally
      ( [ Ast.Expr (print_call "1") ],
        [ match_case ],
        [ Ast.Expr (print_call "3") ] )
  in
  let conditional_order = Mir.evaluation_order (Hir.lower conditional) in
  let binary_order = Mir.evaluation_order (Hir.lower binary) in
  let matching_order = Mir.evaluation_order (Hir.lower matching) in
  let closure_order = Mir.evaluation_order (Hir.lower closure_expression) in
  let exception_finalizer_order =
    Mir.evaluation_order (Hir.lower exception_finalizer)
  in
  let call_order = Mir.evaluation_order (Hir.lower (print_call "1")) in
  check "MIR evaluation order + calls"
    (before Mir.Call_callee Mir.Call_argument call_order);
  check "MIR rewrites `and` to short-circuit conditional"
    (match lowered_and.node with
    | Mir.Conditional (left, right, otherwise) ->
        left.node = Mir.Variable "left"
        && right.node = Mir.Variable "right"
        && otherwise.node = Mir.Literal (Ast.BoolLiteral false)
    | _ -> false);
  check "MIR rewrites `or` to short-circuit conditional"
    (match lowered_or.node with
    | Mir.Conditional (left, otherwise, right) ->
        left.node = Mir.Variable "left"
        && right.node = Mir.Variable "right"
        && otherwise.node = Mir.Literal (Ast.BoolLiteral true)
    | _ -> false);
  check "MIR binary evaluation order"
    (before Mir.Binary_left Mir.Binary_right binary_order);
  check "MIR conditional evaluation order"
    (before Mir.Conditional_condition Mir.Conditional_then conditional_order
    && before Mir.Conditional_then Mir.Conditional_else conditional_order);
  check "MIR matching evaluation order + case guard"
    (before Mir.Match_scrutinee Mir.Match_guard matching_order
    && before Mir.Match_guard Mir.Match_body matching_order);
  let or_pattern_case =
    {
      match_case with
      pattern =
        Ast.OrPattern
          ( Ast.VariablePattern "value",
            Ast.OrPattern
              ( Ast.VariablePattern "other",
                Ast.LiteralPattern (Ast.BoolLiteral true) ) );
    }
  in
  let expanded_cases = Mir.lower_cases [ Hir.lower_case or_pattern_case ] in
  check "MIR matching OR-pattern expansion + nested shared cases"
    (List.length expanded_cases = 3
    && List.for_all
         (fun (case : Mir.mir_case) ->
           match case.pattern with Ast.OrPattern _ -> false | _ -> true)
         expanded_cases);
  check "MIR recursive lowering preserves evaluation-order event streams"
    (Mir.evaluation_order
       (Mir.to_hir_mir_expression
          (Mir.lower_expression (Hir.lower conditional)))
     = conditional_order
    && Mir.evaluation_order
         (Mir.to_hir_mir_expression (Mir.lower_expression (Hir.lower matching)))
       = matching_order
    && Mir.evaluation_order
         (Mir.to_hir_mir_expression
            (Mir.lower_expression (Hir.lower closure_expression)))
       = closure_order
    && Mir.evaluation_order
         (Mir.to_hir_mir_expression
            (Mir.lower_expression (Hir.lower exception_finalizer)))
       = exception_finalizer_order);
  check "MIR closure evaluation order + body"
    (before Mir.Closure_default Mir.Closure_body closure_order);
  check "MIR exception evaluation order"
    (has Mir.Exception_value
       (Mir.evaluation_order (Hir.lower (Ast.Raise (Ast.Variable "x")))));
  check "MIR try + finalizer evaluation order + matching"
    (has Mir.Try_body exception_finalizer_order
    && has Mir.Try_case exception_finalizer_order
    && before Mir.Try_body Mir.Finalizer exception_finalizer_order
    && has Mir.Try_guard exception_finalizer_order);
  expression_roundtrip "MIR preserves evaluation order + calls" binary;
  expression_roundtrip "MIR preserves matching + case guards"
    (Ast.Match (Ast.Variable "x", [ match_case ]));
  expression_roundtrip "MIR preserves closures + defaults" (Ast.Closure closure);
  expression_roundtrip "MIR preserves exception values"
    (Ast.Raise (Ast.Variable "x"));
  expression_roundtrip "MIR preserves try + matching exception"
    (Ast.Try ([ Ast.Expr (print_call "1") ], [ match_case ]));
  expression_roundtrip "MIR preserves try + exception + finalizer expression"
    (Ast.TryFinally
       ( [ Ast.Expr (print_call "1") ],
         [ match_case ],
         [ Ast.Expr (print_call "3") ] ));
  let exception_finalizer_or =
    Mir.lower_expression
      (Hir.lower
         (Ast.TryFinally
            ( [ Ast.Expr (print_call "1") ],
              [ or_pattern_case ],
              [ Ast.Expr (print_call "3") ] )))
  in
  check "MIR exception + finalizer matching OR expansion"
    (match exception_finalizer_or.node with
    | Mir.TryFinally (_, cases, _) -> List.length cases = 3
    | _ -> false);
  statement_roundtrip
    "MIR preserves let + match + closure + exception + finalizer block"
    (Ast.Expr (Ast.Match (Ast.Variable "x", [ match_case ])));
  let elif_statement =
    Hir.lower_statement
      (Ast.If
         {
           condition = Ast.Variable "x";
           then_body = [ Ast.Expr (print_call "1") ];
           elifs =
             [
               (Ast.Variable "y", [ Ast.Expr (print_call "2") ]);
               (Ast.Variable "z", [ Ast.Expr (print_call "3") ]);
             ];
           else_body = Some [ Ast.Expr (print_call "4") ];
           if_span = None;
         })
  in
  let lowered_elif = Mir.lower_statement elif_statement in
  check "MIR normalizes elif chains to nested if/else preserving order"
    (match lowered_elif with
    | Mir.If outer
      when outer.Mir.elifs = []
           && outer.Mir.condition.Mir.node = Mir.Variable "x" -> (
        match outer.Mir.else_body with
        | Some [ Mir.If nested ]
          when nested.Mir.elifs = []
               && nested.Mir.condition.Mir.node = Mir.Variable "y" -> (
            match nested.Mir.else_body with
            | Some [ Mir.If deepest ]
              when deepest.Mir.elifs = []
                   && deepest.Mir.condition.Mir.node = Mir.Variable "z" -> (
                match deepest.Mir.else_body with
                | Some [ _ ] -> true
                | _ -> false)
            | _ -> false)
        | _ -> false)
    | _ -> false);
  let for_block =
    Mir.lower_block
      [
        Hir.lower_statement
          (Ast.For
             ("item", Ast.Variable "items", [ Ast.Expr (print_call "1") ], None));
      ]
  in
  check
    "MIR desugars for to let list/index + while(index < len(list)) + increment"
    (match for_block with
    | [ Mir.Let list_decl; Mir.Let index_decl; Mir.While (condition, body, _) ]
      -> (
        list_decl.Mir.let_value.Mir.node = Mir.Variable "items"
        && index_decl.Mir.let_mutable
        && index_decl.Mir.let_value.Mir.node = Mir.Literal (Ast.IntLiteral "0")
        && (match condition.Mir.node with
           | Mir.Binary
               ( Ast.Less,
                 index,
                 { Mir.node = Mir.Call (callee, [ argument ]); _ } ) ->
               index.Mir.node = Mir.Variable index_decl.Mir.let_name
               && callee.Mir.node = Mir.Variable "len"
               && argument.Mir.value.Mir.node
                  = Mir.Variable list_decl.Mir.let_name
           | _ -> false)
        &&
        match body with
        | [
         Mir.Let item_decl; Mir.Expr _; Mir.Assign (assign_name, increment, _);
        ] -> (
            item_decl.Mir.let_name = "item"
            && item_decl.Mir.let_value.Mir.node
               = (Mir.lower_expression
                    (Hir.lower
                       (Ast.Index
                          ( Ast.Variable list_decl.Mir.let_name,
                            Ast.Variable index_decl.Mir.let_name ))))
                   .Mir.node
            && assign_name = index_decl.Mir.let_name
            &&
            match increment.Mir.node with
            | Mir.Binary (Ast.Add, index, _)
              when index.Mir.node = Mir.Variable index_decl.Mir.let_name ->
                true
            | _ -> false)
        | _ -> false)
    | _ -> false);
  let nested_for_block =
    Mir.lower_block
      [
        Hir.lower_statement
          (Ast.For
             ( "outer",
               Ast.Variable "items",
               [
                 Ast.For
                   ( "inner",
                     Ast.Variable "items",
                     [ Ast.Expr (print_call "2") ],
                     None );
               ],
               None ));
      ]
  in
  check "MIR nested for desugaring allocates distinct list/index temps"
    (match nested_for_block with
    | [
     Mir.Let outer_list;
     Mir.Let outer_index;
     Mir.While
       ( _,
         [
           Mir.Let _outer_item;
           Mir.Let inner_list;
           Mir.Let inner_index;
           Mir.While (inner_condition, _inner_body, _);
           Mir.Assign (outer_assign_name, _, _);
         ],
         _ );
    ] -> (
        outer_list.Mir.let_name <> inner_list.Mir.let_name
        && outer_index.Mir.let_name <> inner_index.Mir.let_name
        && outer_assign_name = outer_index.Mir.let_name
        &&
        match inner_condition.Mir.node with
        | Mir.Binary (Ast.Less, index, _) ->
            index.Mir.node = Mir.Variable inner_index.Mir.let_name
        | _ -> false)
    | _ -> false);
  let anf_binary_block =
    Mir.lower_block
      [
        Hir.lower_statement
          (Ast.Expr (Ast.Binary (Ast.Add, print_call "1", print_call "2")));
      ]
  in
  check
    "MIR evaluation-order normalization binds binary operands in source order"
    (match anf_binary_block with
    | [ Mir.Let left_decl; Mir.Let right_decl; Mir.Expr expression ] -> (
        left_decl.Mir.let_name <> right_decl.Mir.let_name
        && left_decl.Mir.let_value.Mir.node
           = (Mir.lower_expression (Hir.lower (print_call "1"))).Mir.node
        && right_decl.Mir.let_value.Mir.node
           = (Mir.lower_expression (Hir.lower (print_call "2"))).Mir.node
        &&
        match expression.Mir.node with
        | Mir.Binary (Ast.Add, left, right) ->
            left.Mir.node = Mir.Variable left_decl.Mir.let_name
            && right.Mir.node = Mir.Variable right_decl.Mir.let_name
        | _ -> false)
    | _ -> false);
  let anf_call_block =
    Mir.lower_block
      [
        Hir.lower_statement
          (Ast.Expr
             (Ast.Call
                ( Ast.Variable "f",
                  [
                    { name = None; value = print_call "1" };
                    { name = Some "label"; value = print_call "2" };
                  ] )));
      ]
  in
  check
    "MIR evaluation-order normalization binds call arguments in order without \
     binding named callee"
    (match anf_call_block with
    | [ Mir.Let first_decl; Mir.Let second_decl; Mir.Expr expression ] -> (
        first_decl.Mir.let_name <> second_decl.Mir.let_name
        && first_decl.Mir.let_value.Mir.node
           = (Mir.lower_expression (Hir.lower (print_call "1"))).Mir.node
        && second_decl.Mir.let_value.Mir.node
           = (Mir.lower_expression (Hir.lower (print_call "2"))).Mir.node
        &&
        match expression.Mir.node with
        | Mir.Call (callee, [ first; second ]) ->
            callee.Mir.node = Mir.Variable "f"
            && first.Mir.name = None
            && first.Mir.value.Mir.node = Mir.Variable first_decl.Mir.let_name
            && second.Mir.name = Some "label"
            && second.Mir.value.Mir.node = Mir.Variable second_decl.Mir.let_name
        | _ -> false)
    | _ -> false);
  let anf_complex_callee_block =
    Mir.lower_block
      [
        Hir.lower_statement
          (Ast.Expr
             (Ast.Call
                (print_call "1", [ { name = None; value = print_call "2" } ])));
      ]
  in
  check
    "MIR evaluation-order normalization binds complex callee before arguments \
     as indirect call"
    (match anf_complex_callee_block with
    | [ Mir.Let callee_decl; Mir.Let argument_decl; Mir.Expr expression ] -> (
        callee_decl.Mir.let_name <> argument_decl.Mir.let_name
        && callee_decl.Mir.let_value.Mir.node
           = (Mir.lower_expression (Hir.lower (print_call "1"))).Mir.node
        && argument_decl.Mir.let_value.Mir.node
           = (Mir.lower_expression (Hir.lower (print_call "2"))).Mir.node
        &&
        match expression.Mir.node with
        | Mir.CallIndirect (callee, [ argument ]) ->
            callee.Mir.node = Mir.Variable callee_decl.Mir.let_name
            && argument.Mir.value.Mir.node
               = Mir.Variable argument_decl.Mir.let_name
        | _ -> false)
    | _ -> false);
  let anf_index_assign_block =
    Mir.lower_block
      [
        Hir.lower_statement
          (Ast.IndexAssign ("xs", print_call "1", print_call "2", None));
      ]
  in
  check
    "MIR evaluation-order normalization binds index before value in index \
     assignment"
    (match anf_index_assign_block with
    | [
     Mir.Let index_decl;
     Mir.Let value_decl;
     Mir.IndexAssign (name, index, value, _);
    ] ->
        name = "xs"
        && index_decl.Mir.let_value.Mir.node
           = (Mir.lower_expression (Hir.lower (print_call "1"))).Mir.node
        && value_decl.Mir.let_value.Mir.node
           = (Mir.lower_expression (Hir.lower (print_call "2"))).Mir.node
        && index.Mir.node = Mir.Variable index_decl.Mir.let_name
        && value.Mir.node = Mir.Variable value_decl.Mir.let_name
    | _ -> false);
  let capture_closure : Ast.closure_decl =
    {
      closure_params =
        [
          ( "x",
            Ast.Int,
            Some
              (Ast.Binary
                 ( Ast.And,
                   Ast.Variable "seed",
                   Ast.Literal (Ast.BoolLiteral true) )) );
        ];
      closure_return = Some Ast.Int;
      closure_body =
        [
          Ast.Return
            ( Some (Ast.Binary (Ast.Add, Ast.Variable "x", Ast.Variable "seed")),
              None );
        ];
      closure_captures = [ "z"; "x"; "seed"; "z"; "__pia_dict_Ordered_T"; "x" ];
    }
  in
  let lowered_capture_closure =
    Mir.lower_closure (Hir.lower_closure capture_closure)
  in
  check
    "MIR closure conversion canonicalizes checker captures and keeps only used \
     captures in the lowered environment"
    (Mir.closure_captures (Hir.lower_closure capture_closure)
     = [ "__pia_dict_Ordered_T"; "seed"; "z" ]
    && lowered_capture_closure.Mir.closure_captures = [ "seed" ]
    && Mir.closure_environment ~dictionary_captures:[ "__pia_dict_Ordered_T" ]
         lowered_capture_closure
       = [ "seed" ]
    && (match lowered_capture_closure.Mir.closure_params with
       | [ (_, _, Some default) ] -> (
           match default.Mir.node with Mir.Conditional _ -> true | _ -> false)
       | _ -> false)
    &&
    match lowered_capture_closure.Mir.closure_body with
    | [ Mir.Return (Some expression, _) ] -> (
        match expression.Mir.node with
        | Mir.Binary (Ast.Add, _, _) -> true
        | _ -> false)
    | _ -> false);
  let nested_capture_closure : Ast.closure_decl =
    {
      closure_params = [ ("x", Ast.Int, None) ];
      closure_return = Some Ast.Int;
      closure_body =
        [
          Ast.Let
            {
              let_name = "y";
              let_type = None;
              let_value = Ast.Variable "seed";
              let_mutable = false;
              let_recursive = false;
              let_span = None;
            };
          Ast.Let
            {
              let_name = "nested";
              let_type = None;
              let_value =
                Ast.Closure
                  {
                    closure_params = [ ("y", Ast.Int, None) ];
                    closure_return = Some Ast.Int;
                    closure_body =
                      [
                        Ast.Return
                          ( Some
                              (Ast.Binary
                                 (Ast.Add, Ast.Variable "y", Ast.Variable "z")),
                            None );
                      ];
                    closure_captures = [ "y"; "z"; "seed" ];
                  };
              let_mutable = false;
              let_recursive = false;
              let_span = None;
            };
          Ast.Expr (Ast.Binary (Ast.Add, Ast.Variable "x", Ast.Variable "y"));
          Ast.Expr (Ast.Variable "__pia_dict_Ordered_T");
          Ast.Expr
            (Ast.Match
               ( Ast.Variable "seed",
                 [
                   {
                     pattern = Ast.VariablePattern "matched";
                     guard = Some (Ast.Variable "seed");
                     body = [ Ast.Expr (Ast.Variable "matched") ];
                     span = None;
                   };
                 ] ));
        ];
      closure_captures = [ "z"; "x"; "seed"; "z"; "y"; "unused" ];
    }
  in
  let lowered_nested_capture_closure =
    Mir.lower_closure (Hir.lower_closure nested_capture_closure)
  in
  check
    "MIR closure environment respects param/let/pattern shadowing, nested \
     closures and used dictionary captures"
    (Mir.closure_environment lowered_nested_capture_closure = [ "seed"; "z" ]
    && Mir.closure_environment ~dictionary_captures:[ "__pia_dict_Ordered_T" ]
         lowered_nested_capture_closure
       = [ "__pia_dict_Ordered_T"; "seed"; "z" ]
    && lowered_nested_capture_closure.Mir.closure_captures = [ "seed"; "z" ]
    &&
    match lowered_nested_capture_closure.Mir.closure_body with
    | _ :: Mir.Let nested_decl :: _ -> (
        match nested_decl.Mir.let_value.Mir.node with
        | Mir.Closure nested_lowered ->
            nested_lowered.Mir.closure_captures = [ "z" ]
        | _ -> false)
    | _ -> false);
  let generic_capture_closure : Ast.closure_decl =
    {
      closure_params =
        [
          ("value", Ast.Named "T", Some (Ast.Variable "seed"));
          ("items", Ast.ListOf (Ast.Named "T"), None);
        ];
      closure_return = Some (Ast.Named "T");
      closure_body =
        [
          Ast.Expr (Ast.Variable "__pia_dict_Ordered_T");
          Ast.Return
            ( Some
                (Ast.Binary (Ast.Add, Ast.Variable "value", Ast.Variable "seed")),
              None );
        ];
      closure_captures = [ "seed"; "value"; "unused" ];
    }
  in
  let converted_generic =
    Mir.convert_closure ~dictionary_captures:[ "__pia_dict_Ordered_T" ]
      (Hir.lower_closure generic_capture_closure)
  in
  check
    "MIR converted closure erases generic param types and carries explicit \
     environment"
    (List.map (fun param -> param.Mir.name) converted_generic.Mir.params
     = [ "value"; "items" ]
    && (match converted_generic.Mir.params with
       | first :: _ -> (
           match first.Mir.default with
           | Some default -> default.Mir.node = Mir.Variable "seed"
           | None -> false)
       | [] -> false)
    && converted_generic.Mir.environment = [ "__pia_dict_Ordered_T"; "seed" ]
    && Mir.converted_environment converted_generic
       = converted_generic.Mir.environment
    &&
    let hir = Mir.to_hir_converted_closure converted_generic in
    hir.Hir.closure_captures = converted_generic.Mir.environment
    && List.map (fun (_, ty, _) -> ty) hir.Hir.closure_params
       = [ Ast.Unit; Ast.Unit ]
    && hir.Hir.closure_return = None);
  let converted_nested_outer =
    Mir.convert_closure ~dictionary_captures:[ "__pia_dict_Ordered_T" ]
      (Hir.lower_closure nested_capture_closure)
  in
  check "MIR converted closure preserves nested converted environments"
    (converted_nested_outer.Mir.environment
     = [ "__pia_dict_Ordered_T"; "seed"; "z" ]
    &&
    match converted_nested_outer.Mir.body with
    | _ :: Mir.Let nested_decl :: _ -> (
        match nested_decl.Mir.let_value.Mir.node with
        | Mir.Closure nested_mir ->
            let nested_converted =
              Mir.convert_closure (Mir.to_hir_mir_closure_decl nested_mir)
            in
            nested_converted.Mir.environment = [ "z" ]
            && List.map
                 (fun param -> param.Mir.name)
                 nested_converted.Mir.params
               = [ "y" ]
        | _ -> false)
    | _ -> false);
  let dedicated_preserved_ast =
    Ast.TryFinally
      ( [ Ast.Expr (Ast.Closure closure); Ast.Expr (print_call "1") ],
        [ or_pattern_case ],
        [ Ast.Expr (print_call "3") ] )
  in
  let dedicated = Mir.lower_expression (Hir.lower dedicated_preserved_ast) in
  check
    "MIR dedicated types preserve matching/closures/exceptions/finalizers \
     through checked HIR lowering"
    ((match dedicated.Mir.node with
     | Mir.TryFinally (body, cases, finalizer) -> (
         List.length cases = 3
         && List.length finalizer = 1
         &&
         match body with
         | Mir.Expr closure_expression :: _ -> (
             match closure_expression.Mir.node with
             | Mir.Closure _ -> true
             | _ -> false)
         | _ -> false)
     | _ -> false)
    && Mir.to_hir_mir_expression dedicated
       = Mir.to_hir_mir_expression
           (Mir.lower_expression (Hir.lower dedicated_preserved_ast)));
  let dedicated_block =
    Mir.lower_block
      (List.map Hir.lower_statement
         [
           Ast.Expr (Ast.Closure closure);
           Ast.Expr
             (Ast.TryFinally
                ( [ Ast.Expr (print_call "2") ],
                  [ match_case ],
                  [ Ast.Expr (print_call "3") ] ));
         ])
  in
  check "MIR dedicated block preserves closure and try/finally statements"
    ((match dedicated_block with
     | [ Mir.Expr closure_expression; Mir.Expr try_expression ] -> (
         (match closure_expression.Mir.node with
         | Mir.Closure _ -> true
         | _ -> false)
         &&
         match try_expression.Mir.node with
         | Mir.TryFinally (_, _, finalizer) -> List.length finalizer = 1
         | _ -> false)
     | _ -> false)
    && List.map Mir.to_hir_mir_statement dedicated_block
       = List.map Mir.to_hir_mir_statement
           (Mir.lower_block
              (List.map Hir.lower_statement
                 [
                   Ast.Expr (Ast.Closure closure);
                   Ast.Expr
                     (Ast.TryFinally
                        ( [ Ast.Expr (print_call "2") ],
                          [ match_case ],
                          [ Ast.Expr (print_call "3") ] ));
                 ])));
  let typed_callee param_type : Mir.mir_expression =
    {
      type_ =
        Some
          (Pia__Check_types.TFunNamed
             ([ ("value", param_type, None) ], param_type));
      node = Mir.Variable "identity";
    }
  in
  let typed_call param_type literal : Mir.mir_expression =
    {
      type_ = Some param_type;
      node =
        Mir.Call
          ( typed_callee param_type,
            [
              {
                name = None;
                value = { type_ = Some param_type; node = Mir.Literal literal };
              };
            ] );
    }
  in
  let typed_block =
    [
      Mir.Expr (typed_call Pia__Check_types.TInt (Ast.IntLiteral "1"));
      Mir.Expr (typed_call Pia__Check_types.TStr (Ast.StringLiteral "x"));
    ]
  in
  check "MIR monomorphization keys collect typed generic call instantiations"
    (Mir.monomorphization_keys typed_block = [ "int"; "str" ]);
  let typed_value_block =
    [
      Mir.Expr
        {
          type_ = None;
          node =
            Mir.Call
              ( { type_ = None; node = Mir.Variable "apply" },
                [ { name = None; value = typed_callee Pia__Check_types.TInt } ]
              );
        };
    ]
  in
  check "MIR monomorphization collects typed function-value instantiations"
    (List.exists
       (fun (inst : Mir.call_instantiation) ->
         inst.Mir.callee = "identity"
         && inst.Mir.argument_types = [ Pia__Check_types.TInt ])
       (Mir.call_instantiations typed_value_block));
  let mono_resolver name types =
    if name = "identity" && types = [ Pia__Check_types.TInt ] then
      Some "main::identity__mono_int"
    else None
  in
  check "MIR rewrite_function_values rewrites typed function values"
    (match Mir.rewrite_function_values mono_resolver typed_value_block with
    | [ Mir.Expr { node = Mir.Call (_, [ argument ]); _ } ] ->
        argument.Mir.value.Mir.node = Mir.Variable "main::identity__mono_int"
    | _ -> false);
  check "MIR function-value instantiations exclude direct callees"
    (Mir.function_value_instantiations typed_value_block <> []
    && Mir.function_value_instantiations
         [ Mir.Expr (typed_call Pia__Check_types.TInt (Ast.IntLiteral "1")) ]
       = []);
  check "MIR rewrite_function_values leaves direct call callees untouched"
    (match
       Mir.rewrite_function_values mono_resolver
         [ Mir.Expr (typed_call Pia__Check_types.TInt (Ast.IntLiteral "1")) ]
     with
    | [ Mir.Expr { node = Mir.Call (callee, _); _ } ] ->
        callee.Mir.node = Mir.Variable "identity"
    | _ -> false);
  let typed_identity =
    ({
       type_ =
         Some
           (Pia__Check_types.TFunNamed
              ([ ("value", Pia__Check_types.TInt, None) ], Pia__Check_types.TInt));
       node = Hir.Variable "identity";
     }
      : Hir.expression)
  in
  let typed_closure : Hir.closure_decl =
    {
      closure_params =
        [ ("x", Ast.Int, None); ("f", Ast.Unit, Some typed_identity) ];
      closure_return = Some Ast.Int;
      closure_body =
        [
          Hir.Return
            ( Some
                {
                  type_ = Some Pia__Check_types.TInt;
                  node =
                    Hir.Call
                      ( { type_ = None; node = Hir.Variable "apply" },
                        [ { name = None; value = typed_identity } ] );
                },
              None );
        ];
      closure_captures = [];
    }
  in
  let converted_with_resolver =
    Mir.convert_closure ~mono_resolver typed_closure
  in
  let converted_without_resolver = Mir.convert_closure typed_closure in
  check "MIR convert_closure rewrites typed function values before erasure"
    ((match converted_with_resolver.Mir.body with
     | [ Mir.Return (Some returned, _) ] -> (
         match returned.Mir.node with
         | Mir.Call (_, [ argument ]) ->
             argument.Mir.value.Mir.node
             = Mir.Variable "main::identity__mono_int"
         | _ -> false)
     | _ -> false)
    && (match converted_with_resolver.Mir.params with
       | [ _; { Mir.default = Some default; _ } ] ->
           default.Mir.node = Mir.Variable "main::identity__mono_int"
       | _ -> false)
    &&
    match converted_without_resolver.Mir.body with
    | [ Mir.Return (Some returned, _) ] -> (
        match returned.Mir.node with
        | Mir.Call (_, [ argument ]) ->
            argument.Mir.value.Mir.node = Mir.Variable "identity"
        | _ -> false)
    | _ -> false);
  check "HIR Ast roundtrip preserves propagated expression types"
    (let hir_expression : Hir.expression =
       {
         type_ = Some Pia__Check_types.TInt;
         node =
           Hir.Call
             ( {
                 type_ =
                   Some
                     (Pia__Check_types.TFunNamed
                        ( [ ("value", Pia__Check_types.TInt, None) ],
                          Pia__Check_types.TInt ));
                 node = Hir.Variable "identity";
               },
               [
                 {
                   name = None;
                   value =
                     {
                       type_ = Some Pia__Check_types.TInt;
                       node = Hir.Literal (Ast.IntLiteral "1");
                     };
                 };
               ] );
       }
     in
     let roundtripped = Hir.lower (Hir.to_ast hir_expression) in
     match roundtripped.Hir.node with
     | Hir.Call (callee, [ argument ]) -> (
         (match callee.Hir.type_ with
         | Some type_ ->
             Pia__Check_types.type_name (Pia__Check_types.prune type_)
             = "(value: int) -> int"
         | None -> false)
         &&
         match argument.value.Hir.type_ with
         | Some type_ ->
             Pia__Check_types.type_name (Pia__Check_types.prune type_) = "int"
         | None -> false)
     | _ -> false);
  let complex_arg_block =
    Mir.lower_block
      [
        Hir.Expr
          {
            type_ = Some Pia__Check_types.TInt;
            node =
              Hir.Call
                ( {
                    type_ =
                      Some
                        (Pia__Check_types.TFunNamed
                           ( [
                               ( "items",
                                 Pia__Check_types.TList Pia__Check_types.TInt,
                                 None );
                             ],
                             Pia__Check_types.TInt ));
                    node = Hir.Variable "first";
                  },
                  [
                    {
                      name = None;
                      value =
                        {
                          type_ =
                            Some (Pia__Check_types.TList Pia__Check_types.TInt);
                          node =
                            Hir.List
                              [
                                {
                                  type_ = Some Pia__Check_types.TInt;
                                  node = Hir.Literal (Ast.IntLiteral "1");
                                };
                              ];
                        };
                    };
                  ] );
          };
      ]
  in
  check "MIR ANF temps carry complex argument types for monomorphization"
    ((match complex_arg_block with
     | [ Mir.Let temp_decl; Mir.Expr call_expression ] -> (
         match call_expression.Mir.node with
         | Mir.Call (_, [ { name = _; value = arg_value } ]) ->
             temp_decl.Mir.let_value.Mir.type_
             = Some (Pia__Check_types.TList Pia__Check_types.TInt)
             && arg_value.Mir.type_
                = Some (Pia__Check_types.TList Pia__Check_types.TInt)
         | _ -> false)
     | _ -> false)
    && List.exists
         (fun (inst : Mir.call_instantiation) ->
           inst.Mir.callee = "first"
           && inst.Mir.argument_types
              = [ Pia__Check_types.TList Pia__Check_types.TInt ])
         (Mir.call_instantiations complex_arg_block));
  let aliased_block : Mir.mir_block =
    [
      Mir.Let
        {
          let_name = "f";
          let_type = None;
          let_value = { type_ = None; node = Mir.Variable "identity" };
          let_mutable = false;
          let_recursive = false;
          let_span = None;
        };
      Mir.Expr
        {
          type_ = Some Pia__Check_types.TInt;
          node =
            Mir.Call
              ( {
                  type_ =
                    Some
                      (Pia__Check_types.TFun
                         ([ Pia__Check_types.TInt ], Pia__Check_types.TInt));
                  node = Mir.Variable "f";
                },
                [
                  {
                    name = None;
                    value =
                      {
                        type_ = Some Pia__Check_types.TInt;
                        node = Mir.Literal (Ast.IntLiteral "1");
                      };
                  };
                ] );
        };
    ]
  in
  check "MIR aliased function values collect instantiations from concrete uses"
    (List.mem ("identity", [ Pia__Check_types.TInt ])
       (Mir.aliased_function_values aliased_block));
  check "MIR rewrite_aliased_function_values rewrites aliased let values"
    (match Mir.rewrite_aliased_function_values mono_resolver aliased_block with
     | [ Mir.Let let_decl; Mir.Expr _ ] ->
         let_decl.Mir.let_value.Mir.node
         = Mir.Variable "main::identity__mono_int"
     | _ -> false);
  let erased_block = Mir.erase_block_types typed_block in
  check "MIR type erasure removes all expression types preserving structure"
    (Mir.monomorphization_keys erased_block = []
    && (match erased_block with
       | Mir.Expr first :: _ -> (
           match first.Mir.node with
           | Mir.Call (callee, [ argument ]) ->
               first.Mir.type_ = None && callee.Mir.type_ = None
               && argument.Mir.value.Mir.type_ = None
           | _ -> false)
       | _ -> false)
    && List.map
         (fun statement ->
           Hir.to_ast_statement (Mir.to_hir_mir_statement statement))
         erased_block
       = [
           Ast.Expr
             (Ast.Call
                ( Ast.Variable "identity",
                  [ { name = None; value = Ast.Literal (Ast.IntLiteral "1") } ]
                ));
           Ast.Expr
             (Ast.Call
                ( Ast.Variable "identity",
                  [
                    { name = None; value = Ast.Literal (Ast.StringLiteral "x") };
                  ] ));
         ]);
  let optimized_fold =
    Mir.optimize_block
      (Mir.lower_block
         [
           Hir.lower_statement
             (Ast.Expr
                (Ast.Binary
                   ( Ast.Add,
                     Ast.Literal (Ast.IntLiteral "2"),
                     Ast.Literal (Ast.IntLiteral "3") )));
           Hir.lower_statement
             (Ast.Expr
                (Ast.Binary
                   ( Ast.Add,
                     Ast.Literal (Ast.IntLiteral "9223372036854775807"),
                     Ast.Literal (Ast.IntLiteral "1") )));
           Hir.lower_statement
             (Ast.Expr
                (Ast.Conditional
                   ( Ast.Literal (Ast.BoolLiteral true),
                     Ast.Literal (Ast.IntLiteral "7"),
                     Ast.Literal (Ast.IntLiteral "9") )));
         ])
  in
  check
    "MIR optimization folds literal arithmetic and conditionals but not \
     overflow"
    (match optimized_fold with
    | [
     Mir.Expr first_folded;
     Mir.Expr overflow_not_folded;
     Mir.Expr conditional_folded;
    ] ->
        first_folded.Mir.node = Mir.Literal (Ast.IntLiteral "5")
        && (match overflow_not_folded.Mir.node with
           | Mir.Binary (Ast.Add, _, _) -> true
           | _ -> false)
        && conditional_folded.Mir.node = Mir.Literal (Ast.IntLiteral "7")
    | _ -> false);
  let optimized_copy =
    Mir.optimize_block
      (Mir.lower_block
         [
           Hir.lower_statement
             (Ast.Let
                {
                  let_name = "x";
                  let_type = None;
                  let_value = Ast.Literal (Ast.IntLiteral "5");
                  let_mutable = false;
                  let_recursive = false;
                  let_span = None;
                });
           Hir.lower_statement
             (Ast.Expr
                (Ast.Binary
                   (Ast.Add, Ast.Variable "x", Ast.Literal (Ast.IntLiteral "1"))));
           Hir.lower_statement
             (Ast.Assign ("x", Ast.Literal (Ast.IntLiteral "9"), None));
           Hir.lower_statement (Ast.Expr (Ast.Variable "x"));
           Hir.lower_statement
             (Ast.Expr
                (Ast.Closure
                   {
                     closure_params = [];
                     closure_return = Some Ast.Int;
                     closure_body =
                       [ Ast.Return (Some (Ast.Variable "x"), None) ];
                     closure_captures = [ "x" ];
                   }));
         ])
  in
  check
    "MIR copy propagation substitutes immutable literals and invalidates on \
     assign"
    (match optimized_copy with
    | [
     Mir.Let _;
     Mir.Expr substituted;
     Mir.Assign ("x", _, _);
     Mir.Expr after_assign;
     Mir.Expr closure_expression;
    ] -> (
        substituted.Mir.node = Mir.Literal (Ast.IntLiteral "6")
        && after_assign.Mir.node = Mir.Variable "x"
        &&
        match closure_expression.Mir.node with
        | Mir.Closure closure -> (
            match closure.Mir.closure_body with
            | [ Mir.Return (Some return_expression, _) ] ->
                return_expression.Mir.node = Mir.Variable "x"
            | _ -> false)
        | _ -> false)
    | _ -> false);
  let optimized_preserved =
    Mir.optimize_expression
      (Mir.lower_expression (Hir.lower dedicated_preserved_ast))
  in
  check
    "MIR optimization preserves matching/closure/exception/finalizer structure"
    ((match optimized_preserved.Mir.node with
     | Mir.TryFinally (_, cases, finalizer) ->
         List.length cases = 3 && List.length finalizer = 1
     | _ -> false)
    && Hir.to_ast (Mir.to_hir_mir_expression optimized_preserved)
       = Hir.to_ast
           (Mir.to_hir_mir_expression
              (Mir.lower_expression (Hir.lower dedicated_preserved_ast))));
  let small_closure params captures body : Ast.expression =
    Ast.Closure
      {
        closure_params = List.map (fun name -> (name, Ast.Int, None)) params;
        closure_return = Some Ast.Int;
        closure_body = body;
        closure_captures = captures;
      }
  in
  let inline_subject statements =
    Mir.optimize_block
      (List.map
         (fun statement -> Mir.of_hir_statement (Hir.lower_statement statement))
         statements)
  in
  let inline_let name value =
    Ast.Let
      {
        let_name = name;
        let_type = None;
        let_value = value;
        let_mutable = false;
        let_recursive = false;
        let_span = None;
      }
  in
  let add_one_body =
    [
      Ast.Return
        ( Some
            (Ast.Binary
               (Ast.Add, Ast.Variable "x", Ast.Literal (Ast.IntLiteral "1"))),
          None );
    ]
  in
  let inline_call_statement argument =
    Ast.Expr
      (Ast.Call (Ast.Variable "f", [ { name = None; value = argument } ]))
  in
  let optimized_inline =
    inline_subject
      [
        inline_let "f" (small_closure [ "x" ] [] add_one_body);
        inline_call_statement (Ast.Variable "a");
      ]
  in
  check "MIR optimization inlines small non-recursive closure call"
    (match optimized_inline with
    | [ Mir.Let _; Mir.Expr inlined ] -> (
        match inlined.Mir.node with
        | Mir.Binary (Ast.Add, left, right) ->
            left.Mir.node = Mir.Variable "a"
            && right.Mir.node = Mir.Literal (Ast.IntLiteral "1")
        | _ -> false)
    | _ -> false);
  let optimized_impure =
    inline_subject
      [
        inline_let "f" (small_closure [ "x" ] [] add_one_body);
        inline_call_statement (Ast.Call (Ast.Variable "g", []));
      ]
  in
  check "MIR optimization does not inline call with impure argument"
    (match optimized_impure with
    | [ Mir.Let _; Mir.Expr expr ] -> (
        match expr.Mir.node with Mir.Call _ -> true | _ -> false)
    | _ -> false);
  let optimized_captures =
    inline_subject
      [
        inline_let "f" (small_closure [ "x" ] [ "y" ] add_one_body);
        inline_call_statement (Ast.Variable "a");
      ]
  in
  check "MIR optimization does not inline closure with captures"
    (match optimized_captures with
    | [ Mir.Let _; Mir.Expr expr ] -> (
        match expr.Mir.node with Mir.Call _ -> true | _ -> false)
    | _ -> false);
  let optimized_reassigned =
    inline_subject
      [
        inline_let "f" (small_closure [ "x" ] [] add_one_body);
        Ast.Assign ("f", Ast.Variable "other", None);
        inline_call_statement (Ast.Variable "a");
      ]
  in
  check "MIR optimization stops inlining after assignment to closure variable"
    (match optimized_reassigned with
    | [ Mir.Let _; Mir.Assign _; Mir.Expr expr ] -> (
        match expr.Mir.node with Mir.Call _ -> true | _ -> false)
    | _ -> false);
  let optimized_shadow =
    inline_subject
      [
        inline_let "f"
          (small_closure [ "x" ] []
             [
               Ast.Return
                 ( Some
                     (Ast.Match
                        ( Ast.Variable "v",
                          [
                            {
                              pattern = Ast.VariablePattern "x";
                              guard = None;
                              body = [ Ast.Expr (Ast.Variable "x") ];
                              span = None;
                            };
                          ] )),
                   None );
             ]);
        inline_call_statement (Ast.Variable "a");
      ]
  in
  check "MIR optimization inlining respects pattern shadowing of parameters"
    (match optimized_shadow with
    | [ Mir.Let _; Mir.Expr expr ] -> (
        match expr.Mir.node with
        | Mir.Match (_, [ case ]) -> (
            match case.Mir.body with
            | [ Mir.Expr case_expr ] -> case_expr.Mir.node = Mir.Variable "x"
            | _ -> false)
        | _ -> false)
    | _ -> false);
  let optimized_assign_body =
    inline_subject
      [
        inline_let "f"
          (small_closure [ "x" ] []
             [
               Ast.Return
                 ( Some
                     (Ast.Match
                        ( Ast.Variable "v",
                          [
                            {
                              pattern = Ast.AnyPattern;
                              guard = None;
                              body =
                                [
                                  Ast.Assign
                                    ( "other",
                                      Ast.Literal (Ast.IntLiteral "1"),
                                      None );
                                  Ast.Expr (Ast.Variable "x");
                                ];
                              span = None;
                            };
                          ] )),
                   None );
             ]);
        inline_call_statement (Ast.Variable "a");
      ]
  in
  check "MIR optimization does not inline body containing assignments"
    (match optimized_assign_body with
    | [ Mir.Let _; Mir.Expr expr ] -> (
        match expr.Mir.node with Mir.Call _ -> true | _ -> false)
    | _ -> false);
  let named_body statements =
    List.map
      (fun statement -> Mir.of_hir_statement (Hir.lower_statement statement))
      statements
  in
  let inc_body_expression =
    Mir.of_hir_expression
      (Hir.lower
         (Ast.Binary
            (Ast.Add, Ast.Variable "x", Ast.Literal (Ast.IntLiteral "1"))))
  in
  let inc_candidate = ([ "x" ], inc_body_expression) in
  check "MIR single-return inline candidate accepts parameter-only body"
    (match
       Mir.single_return_inline [ "x" ]
         (named_body
            [
              Ast.Return
                ( Some
                    (Ast.Binary
                       ( Ast.Add,
                         Ast.Variable "x",
                         Ast.Literal (Ast.IntLiteral "1") )),
                  None );
            ])
     with
    | Some (params, body) -> (
        params = [ "x" ]
        &&
        match body.Mir.node with
        | Mir.Binary (Ast.Add, left, _) -> left.Mir.node = Mir.Variable "x"
        | _ -> false)
    | None -> false);
  check "MIR single-return inline candidate rejects free-variable body"
    (match
       Mir.single_return_inline [ "x" ]
         (named_body
            [
              Ast.Return
                ( Some (Ast.Binary (Ast.Add, Ast.Variable "x", Ast.Variable "y")),
                  None );
            ])
     with
    | None -> true
    | Some _ -> false);
  check "MIR single-return inline candidate rejects nested return body"
    (match
       Mir.single_return_inline [ "x" ]
         (named_body
            [
              Ast.Expr
                (Ast.Match
                   ( Ast.Variable "v",
                     [
                       {
                         pattern = Ast.AnyPattern;
                         guard = None;
                         body = [ Ast.Return (Some (Ast.Variable "x"), None) ];
                         span = None;
                       };
                     ] ));
            ])
     with
    | None -> true
    | Some _ -> false);
  let named_call_block callee argument =
    Mir.inline_named_calls ~current_module:"main"
      [ ("main::inc", inc_candidate); ("Math::inc", inc_candidate) ]
      (named_body
         [
           Ast.Expr
             (Ast.Call
                (Ast.Variable callee, [ { name = None; value = argument } ]));
         ])
  in
  check "MIR named inlining substitutes same-module short call"
    (match named_call_block "inc" (Ast.Variable "a") with
    | [ Mir.Expr expr ] -> (
        match expr.Mir.node with
        | Mir.Binary (Ast.Add, left, right) ->
            left.Mir.node = Mir.Variable "a"
            && right.Mir.node = Mir.Literal (Ast.IntLiteral "1")
        | _ -> false)
    | _ -> false);
  check "MIR named inlining substitutes dotted cross-module call"
    (match named_call_block "Math.inc" (Ast.Variable "a") with
    | [ Mir.Expr expr ] -> (
        match expr.Mir.node with
        | Mir.Binary (Ast.Add, left, _) -> left.Mir.node = Mir.Variable "a"
        | _ -> false)
    | _ -> false);
  check "MIR named inlining respects local shadowing of function name"
    (match
       Mir.inline_named_calls ~current_module:"main"
         [ ("main::inc", inc_candidate) ]
         (named_body
            [
              inline_let "inc" (Ast.Variable "other");
              Ast.Expr
                (Ast.Call
                   ( Ast.Variable "inc",
                     [ { name = None; value = Ast.Variable "a" } ] ));
            ])
     with
    | [ Mir.Let _; Mir.Expr expr ] -> (
        match expr.Mir.node with Mir.Call _ -> true | _ -> false)
    | _ -> false);
  check "MIR named inlining refuses impure argument"
    (match named_call_block "inc" (Ast.Call (Ast.Variable "g", [])) with
    | [ Mir.Expr expr ] -> (
        match expr.Mir.node with Mir.Call _ -> true | _ -> false)
    | _ -> false);
  let dce_block =
    Mir.eliminate_dead_code
      (Mir.lower_block
         [
           Hir.lower_statement (Ast.Expr (Ast.Literal (Ast.IntLiteral "1")));
           Hir.lower_statement
             (Ast.Let
                {
                  let_name = "dead";
                  let_type = None;
                  let_value = Ast.Literal (Ast.IntLiteral "5");
                  let_mutable = false;
                  let_recursive = false;
                  let_span = None;
                });
           Hir.lower_statement
             (Ast.Let
                {
                  let_name = "used";
                  let_type = None;
                  let_value = Ast.Variable "y";
                  let_mutable = false;
                  let_recursive = false;
                  let_span = None;
                });
           Hir.lower_statement
             (Ast.Expr
                (Ast.Call
                   ( Ast.Variable "print",
                     [ { name = None; value = Ast.Variable "used" } ] )));
           Hir.lower_statement
             (Ast.Return (Some (Ast.Literal (Ast.IntLiteral "2")), None));
           Hir.lower_statement (Ast.Expr (Ast.Literal (Ast.IntLiteral "3")));
         ])
  in
  check
    "MIR dead-code elimination drops pure dead exprs/lets and truncates after \
     return"
    (match dce_block with
    | [ Mir.Let used_decl; Mir.Expr _; Mir.Return (Some returned, _) ] ->
        used_decl.Mir.let_name = "used"
        && returned.Mir.node = Mir.Literal (Ast.IntLiteral "2")
    | _ -> false);
  let dce_capture_block =
    Mir.eliminate_dead_code
      (Mir.lower_block
         [
           Hir.lower_statement
             (Ast.Let
                {
                  let_name = "x";
                  let_type = None;
                  let_value = Ast.Literal (Ast.IntLiteral "5");
                  let_mutable = false;
                  let_recursive = false;
                  let_span = None;
                });
           Hir.lower_statement
             (Ast.Expr
                (Ast.Closure
                   {
                     closure_params = [];
                     closure_return = None;
                     closure_body =
                       [ Ast.Return (Some (Ast.Variable "x"), None) ];
                     closure_captures = [ "x" ];
                   }));
         ])
  in
  check "MIR dead-code elimination keeps lets captured by closures"
    (match dce_capture_block with
    | [ Mir.Let let_decl; Mir.Expr _ ] -> let_decl.Mir.let_name = "x"
    | _ -> false);
  let dce_try_block =
    Mir.eliminate_dead_code
      (Mir.lower_block
         [ Hir.lower_statement (Ast.Expr dedicated_preserved_ast) ])
  in
  check
    "MIR dead-code elimination preserves try/case/finalizer and closure \
     structure"
    (match dce_try_block with
    | [ Mir.Expr try_expression ] -> (
        match try_expression.Mir.node with
        | Mir.TryFinally (body, cases, finalizer) -> (
            List.length cases = 3
            && List.length finalizer = 1
            &&
            match body with
            | Mir.Expr closure_expression :: _ -> (
                match closure_expression.Mir.node with
                | Mir.Closure _ -> true
                | _ -> false)
            | _ -> false)
        | _ -> false)
    | _ -> false);
  let ssa_shadow_block =
    Mir.ssa_rename_block
      (Mir.lower_block
         [
           Hir.lower_statement
             (Ast.Let
                {
                  let_name = "x";
                  let_type = None;
                  let_value = Ast.Literal (Ast.IntLiteral "1");
                  let_mutable = false;
                  let_recursive = false;
                  let_span = None;
                });
           Hir.lower_statement (Ast.Expr (Ast.Variable "x"));
           Hir.lower_statement
             (Ast.Let
                {
                  let_name = "x";
                  let_type = None;
                  let_value = Ast.Literal (Ast.IntLiteral "2");
                  let_mutable = false;
                  let_recursive = false;
                  let_span = None;
                });
           Hir.lower_statement (Ast.Expr (Ast.Variable "x"));
         ])
  in
  check "MIR SSA-lite renames shadowed lets to distinct versions"
    (match ssa_shadow_block with
    | [
     Mir.Let first_decl;
     Mir.Expr first_use;
     Mir.Let second_decl;
     Mir.Expr second_use;
    ] ->
        first_decl.Mir.let_name <> second_decl.Mir.let_name
        && first_use.Mir.node = Mir.Variable first_decl.Mir.let_name
        && second_use.Mir.node = Mir.Variable second_decl.Mir.let_name
    | _ -> false);
  let ssa_capture_block =
    Mir.ssa_rename_block
      (Mir.lower_block
         [
           Hir.lower_statement
             (Ast.Let
                {
                  let_name = "x";
                  let_type = None;
                  let_value = Ast.Literal (Ast.IntLiteral "5");
                  let_mutable = false;
                  let_recursive = false;
                  let_span = None;
                });
           Hir.lower_statement
             (Ast.Expr
                (Ast.Closure
                   {
                     closure_params = [];
                     closure_return = None;
                     closure_body =
                       [ Ast.Return (Some (Ast.Variable "x"), None) ];
                     closure_captures = [ "x" ];
                   }));
         ])
  in
  check "MIR SSA-lite keeps captured let names unchanged"
    (match ssa_capture_block with
    | [ Mir.Let let_decl; Mir.Expr _ ] -> let_decl.Mir.let_name = "x"
    | _ -> false);
  let ssa_preserved =
    Mir.ssa_rename_expression
      (Mir.lower_expression (Hir.lower dedicated_preserved_ast))
  in
  check "MIR SSA-lite preserves matching/closure/exception/finalizer structure"
    ((match ssa_preserved.Mir.node with
     | Mir.TryFinally (_, cases, finalizer) ->
         List.length cases = 3 && List.length finalizer = 1
     | _ -> false)
    && Hir.to_ast (Mir.to_hir_mir_expression ssa_preserved)
       = Hir.to_ast
           (Mir.to_hir_mir_expression
              (Mir.lower_expression (Hir.lower dedicated_preserved_ast))));
  let phi_if_block =
    Mir.ssa_rename_block
      (Mir.lower_block
         [
           Hir.lower_statement
             (Ast.Let
                {
                  let_name = "x";
                  let_type = None;
                  let_value = Ast.Literal (Ast.IntLiteral "1");
                  let_mutable = true;
                  let_recursive = false;
                  let_span = None;
                });
           Hir.lower_statement
             (Ast.If
                {
                  condition = Ast.Variable "c";
                  then_body =
                    [ Ast.Assign ("x", Ast.Literal (Ast.IntLiteral "2"), None) ];
                  elifs = [];
                  else_body =
                    Some
                      [
                        Ast.Assign ("x", Ast.Literal (Ast.IntLiteral "3"), None);
                      ];
                  if_span = None;
                });
           Hir.lower_statement (Ast.Expr (Ast.Variable "x"));
         ])
  in
  check "MIR SSA phi node joins if branches for subsequently used variable"
    (match phi_if_block with
    | [
     Mir.Let let_decl;
     Mir.Let join_decl;
     Mir.If if_stmt;
     Mir.Phi phi;
     Mir.Expr use_expression;
    ] -> (
        match (if_stmt.Mir.then_body, if_stmt.Mir.else_body) with
        | ( [ Mir.Let then_decl; Mir.Assign (then_target, then_value, _) ],
            Some [ Mir.Let else_decl; Mir.Assign (else_target, else_value, _) ]
          ) ->
            join_decl.Mir.let_value.Mir.node
            = Mir.Variable let_decl.Mir.let_name
            && phi.Mir.phi_target = join_decl.Mir.let_name
            && phi.Mir.phi_inputs
               = [
                   ("then", then_decl.Mir.let_name);
                   ("else", else_decl.Mir.let_name);
                 ]
            && then_target = join_decl.Mir.let_name
            && then_value.Mir.node = Mir.Variable then_decl.Mir.let_name
            && else_target = join_decl.Mir.let_name
            && else_value.Mir.node = Mir.Variable else_decl.Mir.let_name
            && use_expression.Mir.node = Mir.Variable join_decl.Mir.let_name
        | _ -> false)
    | _ -> false);
  let phi_match_block =
    Mir.ssa_rename_block
      (Mir.lower_block
         [
           Hir.lower_statement
             (Ast.Let
                {
                  let_name = "x";
                  let_type = None;
                  let_value = Ast.Literal (Ast.IntLiteral "1");
                  let_mutable = true;
                  let_recursive = false;
                  let_span = None;
                });
           Hir.lower_statement
             (Ast.Expr
                (Ast.Match
                   ( Ast.Variable "v",
                     [
                       {
                         pattern = Ast.LiteralPattern (Ast.IntLiteral "0");
                         guard = None;
                         body =
                           [
                             Ast.Assign
                               ("x", Ast.Literal (Ast.IntLiteral "2"), None);
                           ];
                         span = None;
                       };
                       {
                         pattern = Ast.AnyPattern;
                         guard = None;
                         body =
                           [
                             Ast.Assign
                               ("x", Ast.Literal (Ast.IntLiteral "3"), None);
                           ];
                         span = None;
                       };
                     ] )));
           Hir.lower_statement (Ast.Expr (Ast.Variable "x"));
         ])
  in
  check "MIR SSA phi node joins match cases for subsequently used variable"
    (match phi_match_block with
    | [
     Mir.Let let_decl;
     Mir.Let join_decl;
     Mir.Expr match_expression;
     Mir.Phi phi;
     Mir.Expr use_expression;
    ] -> (
        match match_expression.Mir.node with
        | Mir.Match (_, [ first_case; second_case ]) -> (
            match (first_case.Mir.body, second_case.Mir.body) with
            | ( [ Mir.Let first_decl; Mir.Assign (first_target, first_value, _) ],
                [
                  Mir.Let second_decl;
                  Mir.Assign (second_target, second_value, _);
                ] ) ->
                join_decl.Mir.let_value.Mir.node
                = Mir.Variable let_decl.Mir.let_name
                && phi.Mir.phi_target = join_decl.Mir.let_name
                && phi.Mir.phi_inputs
                   = [
                       ("case1", first_decl.Mir.let_name);
                       ("case2", second_decl.Mir.let_name);
                     ]
                && first_target = join_decl.Mir.let_name
                && first_value.Mir.node = Mir.Variable first_decl.Mir.let_name
                && second_target = join_decl.Mir.let_name
                && second_value.Mir.node = Mir.Variable second_decl.Mir.let_name
                && use_expression.Mir.node = Mir.Variable join_decl.Mir.let_name
            | _ -> false)
        | _ -> false)
    | _ -> false);
  let phi_try_block =
    Mir.ssa_rename_block
      (Mir.lower_block
         [
           Hir.lower_statement
             (Ast.Let
                {
                  let_name = "x";
                  let_type = None;
                  let_value = Ast.Literal (Ast.IntLiteral "1");
                  let_mutable = true;
                  let_recursive = false;
                  let_span = None;
                });
           Hir.lower_statement
             (Ast.Expr
                (Ast.TryFinally
                   ( [ Ast.Assign ("x", Ast.Literal (Ast.IntLiteral "2"), None) ],
                     [
                       {
                         pattern = Ast.VariablePattern "e";
                         guard = None;
                         body =
                           [
                             Ast.Assign
                               ("x", Ast.Literal (Ast.IntLiteral "3"), None);
                           ];
                         span = None;
                       };
                     ],
                     [ Ast.Expr (print_call "9") ] )));
           Hir.lower_statement (Ast.Expr (Ast.Variable "x"));
         ])
  in
  check "MIR SSA phi node joins try/case for subsequently used variable"
    (match phi_try_block with
    | [
     Mir.Let let_decl;
     Mir.Let join_decl;
     Mir.Expr try_expression;
     Mir.Phi phi;
     Mir.Expr use_expression;
    ] -> (
        match try_expression.Mir.node with
        | Mir.TryFinally (try_body, cases, _finalizer) -> (
            match (try_body, cases) with
            | ( [
                  Mir.Assign (try_target, try_value, _);
                  Mir.Assign (try_copy_target, try_copy_value, _);
                ],
                [ case ] ) -> (
                match case.Mir.body with
                | [ Mir.Let case_decl; Mir.Assign (case_target, case_value, _) ]
                  ->
                    join_decl.Mir.let_value.Mir.node
                    = Mir.Variable let_decl.Mir.let_name
                    && try_target = let_decl.Mir.let_name
                    && try_copy_target = join_decl.Mir.let_name
                    && try_copy_value.Mir.node
                       = Mir.Variable let_decl.Mir.let_name
                    && try_value.Mir.node = Mir.Literal (Ast.IntLiteral "2")
                    && phi.Mir.phi_target = join_decl.Mir.let_name
                    && phi.Mir.phi_inputs
                       = [
                           ("try", let_decl.Mir.let_name);
                           ("case1", case_decl.Mir.let_name);
                           ("finalizer", join_decl.Mir.let_name);
                         ]
                    && case_target = join_decl.Mir.let_name
                    && case_value.Mir.node = Mir.Variable case_decl.Mir.let_name
                    && use_expression.Mir.node
                       = Mir.Variable join_decl.Mir.let_name
                | _ -> false)
            | _ -> false)
        | _ -> false)
    | _ -> false);
  let ssa_versioned_assign_block =
    Mir.ssa_rename_block
      (Mir.lower_block
         [
           Hir.lower_statement
             (Ast.Let
                {
                  let_name = "x";
                  let_type = None;
                  let_value = Ast.Literal (Ast.IntLiteral "1");
                  let_mutable = true;
                  let_recursive = false;
                  let_span = None;
                });
           Hir.lower_statement
             (Ast.Assign ("x", Ast.Literal (Ast.IntLiteral "2"), None));
           Hir.lower_statement (Ast.Expr (Ast.Variable "x"));
           Hir.lower_statement
             (Ast.Assign ("x", Ast.Literal (Ast.IntLiteral "3"), None));
           Hir.lower_statement (Ast.Expr (Ast.Variable "x"));
         ])
  in
  check "MIR SSA versions assigns of non-captured variables"
    (match ssa_versioned_assign_block with
    | [
     Mir.Let first_decl;
     Mir.Let second_decl;
     Mir.Expr first_use;
     Mir.Let third_decl;
     Mir.Expr second_use;
    ] ->
        first_decl.Mir.let_name <> second_decl.Mir.let_name
        && second_decl.Mir.let_name <> third_decl.Mir.let_name
        && first_use.Mir.node = Mir.Variable second_decl.Mir.let_name
        && second_use.Mir.node = Mir.Variable third_decl.Mir.let_name
    | _ -> false);
  let ssa_captured_assign_block =
    Mir.ssa_rename_block
      (Mir.lower_block
         [
           Hir.lower_statement
             (Ast.Let
                {
                  let_name = "x";
                  let_type = None;
                  let_value = Ast.Literal (Ast.IntLiteral "1");
                  let_mutable = true;
                  let_recursive = false;
                  let_span = None;
                });
           Hir.lower_statement
             (Ast.Assign ("x", Ast.Literal (Ast.IntLiteral "2"), None));
           Hir.lower_statement
             (Ast.Expr
                (Ast.Closure
                   {
                     closure_params = [];
                     closure_return = None;
                     closure_body =
                       [ Ast.Return (Some (Ast.Variable "x"), None) ];
                     closure_captures = [ "x" ];
                   }));
           Hir.lower_statement (Ast.Expr (Ast.Variable "x"));
         ])
  in
  check "MIR SSA keeps assigns of captured variables on the shared cell"
    (match ssa_captured_assign_block with
    | [
     Mir.Let let_decl;
     Mir.Assign (target, _, _);
     Mir.Expr _;
     Mir.Expr use_expression;
    ] ->
        let_decl.Mir.let_name = "x"
        && target = "x"
        && use_expression.Mir.node = Mir.Variable "x"
    | _ -> false);
  let phi_while_block =
    Mir.ssa_rename_block
      (Mir.lower_block
         [
           Hir.lower_statement
             (Ast.Let
                {
                  let_name = "x";
                  let_type = None;
                  let_value = Ast.Literal (Ast.IntLiteral "0");
                  let_mutable = true;
                  let_recursive = false;
                  let_span = None;
                });
           Hir.lower_statement
             (Ast.While
                ( Ast.Binary
                    ( Ast.Less,
                      Ast.Variable "x",
                      Ast.Literal (Ast.IntLiteral "3") ),
                  [
                    Ast.Assign
                      ( "x",
                        Ast.Binary
                          ( Ast.Add,
                            Ast.Variable "x",
                            Ast.Literal (Ast.IntLiteral "1") ),
                        None );
                  ],
                  None ));
           Hir.lower_statement (Ast.Expr (Ast.Variable "x"));
         ])
  in
  check "MIR SSA loop-head phi joins while entry and back-edge"
    (match phi_while_block with
    | [
     Mir.Let let_decl;
     Mir.Let phi_decl;
     Mir.Phi phi;
     Mir.While (condition, body, _);
     Mir.Expr use_expression;
    ] -> (
        match (condition.Mir.node, body) with
        | ( Mir.Binary (Ast.Less, { node = Mir.Variable condition_name; _ }, _),
            [ Mir.Let body_decl; Mir.Assign (copy_target, copy_value, _) ] ) ->
            phi_decl.Mir.let_value.Mir.node = Mir.Variable let_decl.Mir.let_name
            && condition_name = phi_decl.Mir.let_name
            && phi.Mir.phi_target = phi_decl.Mir.let_name
            && phi.Mir.phi_inputs
               = [
                   ("entry", let_decl.Mir.let_name);
                   ("loop", body_decl.Mir.let_name);
                 ]
            && copy_target = phi_decl.Mir.let_name
            && copy_value.Mir.node = Mir.Variable body_decl.Mir.let_name
            && use_expression.Mir.node = Mir.Variable phi_decl.Mir.let_name
        | _ -> false)
    | _ -> false);
  let nested_match_block =
    Mir.ssa_rename_block
      (List.map
         (fun statement -> Mir.of_hir_statement (Hir.lower_statement statement))
         [
           Ast.Let
             {
               let_name = "x";
               let_type = None;
               let_value = Ast.Literal (Ast.IntLiteral "1");
               let_mutable = true;
               let_recursive = false;
               let_span = None;
             };
           Ast.Let
             {
               let_name = "y";
               let_type = None;
               let_value =
                 Ast.Binary
                   ( Ast.Add,
                     Ast.Variable "x",
                     Ast.Match
                       ( Ast.Variable "v",
                         [
                           {
                             pattern = Ast.AnyPattern;
                             guard = None;
                             body =
                               [
                                 Ast.Assign
                                   ("x", Ast.Literal (Ast.IntLiteral "2"), None);
                                 Ast.Expr (Ast.Literal (Ast.IntLiteral "10"));
                               ];
                             span = None;
                           };
                         ] ) );
               let_mutable = false;
               let_recursive = false;
               let_span = None;
             };
           Ast.Expr (Ast.Variable "x");
           Ast.Expr (Ast.Variable "y");
         ])
  in
  check "MIR SSA nested match in let binary operand materializes join"
    (match nested_match_block with
    | [
     Mir.Let let_decl;
     Mir.Let join_decl;
     Mir.Let y_decl;
     Mir.Phi phi;
     Mir.Expr x_use;
     Mir.Expr y_use;
    ] -> (
        match y_decl.Mir.let_value.Mir.node with
        | Mir.Binary (Ast.Add, left, right) -> (
            match right.Mir.node with
            | Mir.Match (_, [ case ]) -> (
                match case.Mir.body with
                | [
                 Mir.Let case_decl;
                 Mir.Let temp_decl;
                 Mir.Assign (copy_target, copy_value, _);
                 Mir.Expr temp_use;
                ] ->
                    join_decl.Mir.let_value.Mir.node
                    = Mir.Variable let_decl.Mir.let_name
                    && left.Mir.node = Mir.Variable let_decl.Mir.let_name
                    && copy_target = join_decl.Mir.let_name
                    && copy_value.Mir.node = Mir.Variable case_decl.Mir.let_name
                    && temp_decl.Mir.let_value.Mir.node
                       = Mir.Literal (Ast.IntLiteral "10")
                    && temp_use.Mir.node = Mir.Variable temp_decl.Mir.let_name
                    && phi.Mir.phi_target = join_decl.Mir.let_name
                    && phi.Mir.phi_inputs
                       = [ ("case1", case_decl.Mir.let_name) ]
                    && x_use.Mir.node = Mir.Variable join_decl.Mir.let_name
                    && y_use.Mir.node = Mir.Variable y_decl.Mir.let_name
                | _ -> false)
            | _ -> false)
        | _ -> false)
    | _ -> false);
  let nested_try_block =
    Mir.ssa_rename_block
      (List.map
         (fun statement -> Mir.of_hir_statement (Hir.lower_statement statement))
         [
           Ast.Let
             {
               let_name = "x";
               let_type = None;
               let_value = Ast.Literal (Ast.IntLiteral "1");
               let_mutable = true;
               let_recursive = false;
               let_span = None;
             };
           Ast.Return
             ( Some
                 (Ast.Binary
                    ( Ast.Add,
                      Ast.Variable "x",
                      Ast.Try
                        ( [
                            Ast.Assign
                              ("x", Ast.Literal (Ast.IntLiteral "2"), None);
                            Ast.Expr (Ast.Literal (Ast.IntLiteral "20"));
                          ],
                          [
                            {
                              pattern = Ast.VariablePattern "e";
                              guard = None;
                              body =
                                [
                                  Ast.Assign
                                    ("x", Ast.Literal (Ast.IntLiteral "3"), None);
                                  Ast.Expr (Ast.Literal (Ast.IntLiteral "30"));
                                ];
                              span = None;
                            };
                          ] ) )),
               None );
         ])
  in
  check "MIR SSA nested try in return operand materializes join"
    (match nested_try_block with
    | [
     Mir.Let let_decl;
     Mir.Let join_decl;
     Mir.Return (Some returned, _);
     Mir.Phi phi;
    ] -> (
        match returned.Mir.node with
        | Mir.Binary (_, left, right) -> (
            match right.Mir.node with
            | Mir.Try (try_body, [ case ]) -> (
                match (try_body, case.Mir.body) with
                | ( [
                      Mir.Assign (try_target, _, _);
                      Mir.Let try_temp;
                      Mir.Assign (try_copy_target, try_copy_value, _);
                      Mir.Expr try_temp_use;
                    ],
                    [
                      Mir.Let case_decl;
                      Mir.Let case_temp;
                      Mir.Assign (case_copy_target, case_copy_value, _);
                      Mir.Expr case_temp_use;
                    ] ) ->
                    join_decl.Mir.let_value.Mir.node
                    = Mir.Variable let_decl.Mir.let_name
                    && left.Mir.node = Mir.Variable let_decl.Mir.let_name
                    && try_target = let_decl.Mir.let_name
                    && try_copy_target = join_decl.Mir.let_name
                    && try_copy_value.Mir.node
                       = Mir.Variable let_decl.Mir.let_name
                    && try_temp.Mir.let_value.Mir.node
                       = Mir.Literal (Ast.IntLiteral "20")
                    && try_temp_use.Mir.node
                       = Mir.Variable try_temp.Mir.let_name
                    && case_copy_target = join_decl.Mir.let_name
                    && case_copy_value.Mir.node
                       = Mir.Variable case_decl.Mir.let_name
                    && case_temp_use.Mir.node
                       = Mir.Variable case_temp.Mir.let_name
                    && phi.Mir.phi_target = join_decl.Mir.let_name
                    && phi.Mir.phi_inputs
                       = [
                           ("try", let_decl.Mir.let_name);
                           ("case1", case_decl.Mir.let_name);
                         ]
                | _ -> false)
            | _ -> false)
        | _ -> false)
    | _ -> false);
  let nested_if_block =
    Mir.ssa_rename_block
      (List.map
         (fun statement -> Mir.of_hir_statement (Hir.lower_statement statement))
         [
           Ast.Let
             {
               let_name = "x";
               let_type = None;
               let_value = Ast.Literal (Ast.IntLiteral "1");
               let_mutable = true;
               let_recursive = false;
               let_span = None;
             };
           Ast.If
             {
               condition =
                 Ast.Match
                   ( Ast.Variable "v",
                     [
                       {
                         pattern = Ast.AnyPattern;
                         guard = None;
                         body =
                           [
                             Ast.Assign
                               ("x", Ast.Literal (Ast.IntLiteral "2"), None);
                             Ast.Expr (Ast.Literal (Ast.BoolLiteral true));
                           ];
                         span = None;
                       };
                     ] );
               then_body = [ Ast.Expr (Ast.Variable "x") ];
               elifs = [];
               else_body = Some [ Ast.Expr (Ast.Variable "x") ];
               if_span = None;
             };
           Ast.Expr (Ast.Variable "x");
         ])
  in
  check "MIR SSA nested match in if condition threads join into branches"
    (match nested_if_block with
    | [
     Mir.Let let_decl;
     Mir.Let join_decl;
     Mir.If if_stmt;
     Mir.Phi phi;
     Mir.Expr use_expression;
    ] -> (
        match
          ( if_stmt.Mir.then_body,
            if_stmt.Mir.else_body,
            if_stmt.Mir.condition.Mir.node )
        with
        | ( [ Mir.Expr then_use ],
            Some [ Mir.Expr else_use ],
            Mir.Match (_, [ case ]) ) -> (
            match case.Mir.body with
            | [
             Mir.Let case_decl;
             Mir.Let temp_decl;
             Mir.Assign (copy_target, copy_value, _);
             Mir.Expr temp_use;
            ] ->
                join_decl.Mir.let_value.Mir.node
                = Mir.Variable let_decl.Mir.let_name
                && then_use.Mir.node = Mir.Variable join_decl.Mir.let_name
                && else_use.Mir.node = Mir.Variable join_decl.Mir.let_name
                && copy_target = join_decl.Mir.let_name
                && copy_value.Mir.node = Mir.Variable case_decl.Mir.let_name
                && temp_decl.Mir.let_value.Mir.node
                   = Mir.Literal (Ast.BoolLiteral true)
                && temp_use.Mir.node = Mir.Variable temp_decl.Mir.let_name
                && phi.Mir.phi_target = join_decl.Mir.let_name
                && phi.Mir.phi_inputs = [ ("case1", case_decl.Mir.let_name) ]
                && use_expression.Mir.node = Mir.Variable join_decl.Mir.let_name
            | _ -> false)
        | _ -> false)
    | _ -> false);
  let nested_while_block =
    Mir.ssa_rename_block
      (List.map
         (fun statement -> Mir.of_hir_statement (Hir.lower_statement statement))
         [
           Ast.Let
             {
               let_name = "x";
               let_type = None;
               let_value = Ast.Literal (Ast.IntLiteral "0");
               let_mutable = true;
               let_recursive = false;
               let_span = None;
             };
           Ast.While
             ( Ast.Match
                 ( Ast.Variable "c",
                   [
                     {
                       pattern = Ast.AnyPattern;
                       guard = None;
                       body =
                         [
                           Ast.Assign
                             ( "x",
                               Ast.Binary
                                 ( Ast.Add,
                                   Ast.Variable "x",
                                   Ast.Literal (Ast.IntLiteral "1") ),
                               None );
                           Ast.Expr
                             (Ast.Binary
                                ( Ast.Less,
                                  Ast.Variable "x",
                                  Ast.Literal (Ast.IntLiteral "3") ));
                         ];
                       span = None;
                     };
                   ] ),
               [ Ast.Expr (Ast.Variable "x") ],
               None );
           Ast.Expr (Ast.Variable "x");
         ])
  in
  check "MIR SSA nested match in while condition threads join into body"
    (match nested_while_block with
    | [
     Mir.Let let_decl;
     Mir.Let join_decl;
     Mir.While (condition, body, _);
     Mir.Phi phi;
     Mir.Expr use_expression;
    ] -> (
        match (condition.Mir.node, body) with
        | Mir.Match (_, [ case ]), [ Mir.Expr body_use ] -> (
            match case.Mir.body with
            | [
             Mir.Let incr_decl;
             Mir.Let temp_decl;
             Mir.Assign (copy_target, copy_value, _);
             Mir.Expr temp_use;
            ] ->
                join_decl.Mir.let_value.Mir.node
                = Mir.Variable let_decl.Mir.let_name
                && (match incr_decl.Mir.let_value.Mir.node with
                   | Mir.Binary (_, incr_left, _) ->
                       incr_left.Mir.node = Mir.Variable let_decl.Mir.let_name
                   | _ -> false)
                && (match temp_decl.Mir.let_value.Mir.node with
                   | Mir.Binary (_, temp_left, _) ->
                       temp_left.Mir.node = Mir.Variable incr_decl.Mir.let_name
                   | _ -> false)
                && copy_target = join_decl.Mir.let_name
                && copy_value.Mir.node = Mir.Variable incr_decl.Mir.let_name
                && temp_use.Mir.node = Mir.Variable temp_decl.Mir.let_name
                && phi.Mir.phi_target = join_decl.Mir.let_name
                && phi.Mir.phi_inputs = [ ("case1", incr_decl.Mir.let_name) ]
                && body_use.Mir.node = Mir.Variable join_decl.Mir.let_name
                && use_expression.Mir.node = Mir.Variable join_decl.Mir.let_name
            | _ -> false)
        | _ -> false)
    | _ -> false);
  let conditional_match_block =
    Mir.ssa_rename_block
      (List.map
         (fun statement -> Mir.of_hir_statement (Hir.lower_statement statement))
         [
           Ast.Let
             {
               let_name = "x";
               let_type = None;
               let_value = Ast.Literal (Ast.IntLiteral "1");
               let_mutable = true;
               let_recursive = false;
               let_span = None;
             };
           Ast.Let
             {
               let_name = "y";
               let_type = None;
               let_value =
                 Ast.Binary
                   ( Ast.Add,
                     Ast.Conditional
                       ( Ast.Variable "c",
                         Ast.Match
                           ( Ast.Variable "v",
                             [
                               {
                                 pattern = Ast.AnyPattern;
                                 guard = None;
                                 body =
                                   [
                                     Ast.Assign
                                       ( "x",
                                         Ast.Literal (Ast.IntLiteral "2"),
                                         None );
                                     Ast.Expr
                                       (Ast.Literal (Ast.IntLiteral "10"));
                                   ];
                                 span = None;
                               };
                             ] ),
                         Ast.Literal (Ast.IntLiteral "20") ),
                     Ast.Variable "x" );
               let_mutable = false;
               let_recursive = false;
               let_span = None;
             };
           Ast.Expr (Ast.Variable "x");
         ])
  in
  check "MIR SSA conditional arm nested match materializes join via match"
    (match conditional_match_block with
    | [
     Mir.Let let_decl;
     Mir.Let join_decl;
     Mir.Let y_decl;
     Mir.Phi phi;
     Mir.Expr use_expression;
    ] -> (
        match y_decl.Mir.let_value.Mir.node with
        | Mir.Binary (_, conditional, right) -> (
            match conditional.Mir.node with
            | Mir.Match (_, [ then_case; else_case ]) -> (
                match (then_case.Mir.body, else_case.Mir.body) with
                | ( [
                      Mir.Let nested_join;
                      Mir.Phi nested_phi;
                      Mir.Let _then_temp;
                      Mir.Assign (then_copy_target, then_copy_value, _);
                      Mir.Expr _then_use;
                    ],
                    [
                      Mir.Let _else_temp;
                      Mir.Assign (else_copy_target, else_copy_value, _);
                      Mir.Expr _else_use;
                    ] ) ->
                    then_case.Mir.pattern
                    = Ast.LiteralPattern (Ast.BoolLiteral true)
                    && else_case.Mir.pattern
                       = Ast.LiteralPattern (Ast.BoolLiteral false)
                    && join_decl.Mir.let_value.Mir.node
                       = Mir.Variable let_decl.Mir.let_name
                    && right.Mir.node = Mir.Variable join_decl.Mir.let_name
                    && then_copy_target = join_decl.Mir.let_name
                    && then_copy_value.Mir.node
                       = Mir.Variable nested_join.Mir.let_name
                    && nested_phi.Mir.phi_target = nested_join.Mir.let_name
                    && else_copy_target = join_decl.Mir.let_name
                    && else_copy_value.Mir.node
                       = Mir.Variable let_decl.Mir.let_name
                    && phi.Mir.phi_target = join_decl.Mir.let_name
                    && phi.Mir.phi_inputs
                       = [
                           ("then", nested_join.Mir.let_name);
                           ("else", let_decl.Mir.let_name);
                         ]
                    && use_expression.Mir.node
                       = Mir.Variable join_decl.Mir.let_name
                | _ -> false)
            | _ -> false)
        | _ -> false)
    | _ -> false);
  let conditional_try_block =
    Mir.ssa_rename_block
      (List.map
         (fun statement -> Mir.of_hir_statement (Hir.lower_statement statement))
         [
           Ast.Let
             {
               let_name = "x";
               let_type = None;
               let_value = Ast.Literal (Ast.IntLiteral "1");
               let_mutable = true;
               let_recursive = false;
               let_span = None;
             };
           Ast.Let
             {
               let_name = "y";
               let_type = None;
               let_value =
                 Ast.Conditional
                   ( Ast.Variable "c",
                     Ast.Literal (Ast.IntLiteral "10"),
                     Ast.Try
                       ( [
                           Ast.Assign
                             ("x", Ast.Literal (Ast.IntLiteral "3"), None);
                           Ast.Expr (Ast.Literal (Ast.IntLiteral "20"));
                         ],
                         [
                           {
                             pattern = Ast.AnyPattern;
                             guard = None;
                             body =
                               [
                                 Ast.Assign
                                   ("x", Ast.Literal (Ast.IntLiteral "4"), None);
                                 Ast.Expr (Ast.Literal (Ast.IntLiteral "30"));
                               ];
                             span = None;
                           };
                         ] ) );
               let_mutable = false;
               let_recursive = false;
               let_span = None;
             };
           Ast.Expr (Ast.Variable "x");
         ])
  in
  check "MIR SSA conditional else-arm try materializes join"
    (match conditional_try_block with
    | [
     Mir.Let let_decl;
     Mir.Let join_decl;
     Mir.Let y_decl;
     Mir.Phi phi;
     Mir.Expr use_expression;
    ] -> (
        match y_decl.Mir.let_value.Mir.node with
        | Mir.Match (_, [ then_case; else_case ]) -> (
            match (then_case.Mir.body, else_case.Mir.body) with
            | ( [
                  Mir.Let _then_temp;
                  Mir.Assign (then_copy_target, then_copy_value, _);
                  Mir.Expr _then_use;
                ],
                [
                  Mir.Let try_join;
                  Mir.Phi _try_phi;
                  Mir.Let else_temp;
                  Mir.Assign (else_copy_target, else_copy_value, _);
                  Mir.Expr _else_use;
                ] ) ->
                then_copy_target = join_decl.Mir.let_name
                && then_copy_value.Mir.node = Mir.Variable let_decl.Mir.let_name
                && (match else_temp.Mir.let_value.Mir.node with
                   | Mir.Try _ -> true
                   | _ -> false)
                && else_copy_target = join_decl.Mir.let_name
                && else_copy_value.Mir.node = Mir.Variable try_join.Mir.let_name
                && phi.Mir.phi_target = join_decl.Mir.let_name
                && phi.Mir.phi_inputs
                   = [
                       ("then", let_decl.Mir.let_name);
                       ("else", try_join.Mir.let_name);
                     ]
                && use_expression.Mir.node = Mir.Variable join_decl.Mir.let_name
            | _ -> false)
        | _ -> false)
    | _ -> false);
  let conditional_plain_block =
    Mir.ssa_rename_block
      (List.map
         (fun statement -> Mir.of_hir_statement (Hir.lower_statement statement))
         [
           Ast.Let
             {
               let_name = "x";
               let_type = None;
               let_value = Ast.Literal (Ast.IntLiteral "1");
               let_mutable = true;
               let_recursive = false;
               let_span = None;
             };
           Ast.Let
             {
               let_name = "y";
               let_type = None;
               let_value =
                 Ast.Conditional
                   ( Ast.Variable "c",
                     Ast.Binary
                       ( Ast.Add,
                         Ast.Variable "x",
                         Ast.Literal (Ast.IntLiteral "1") ),
                     Ast.Binary
                       ( Ast.Add,
                         Ast.Variable "x",
                         Ast.Literal (Ast.IntLiteral "2") ) );
               let_mutable = false;
               let_recursive = false;
               let_span = None;
             };
         ])
  in
  check "MIR SSA conditional without arm assignments stays conditional"
    (match conditional_plain_block with
    | [ Mir.Let let_decl; Mir.Let y_decl ] -> (
        match y_decl.Mir.let_value.Mir.node with
        | Mir.Conditional (_, then_value, else_value) -> (
            match (then_value.Mir.node, else_value.Mir.node) with
            | Mir.Binary (_, then_left, _), Mir.Binary (_, else_left, _) ->
                then_left.Mir.node = Mir.Variable let_decl.Mir.let_name
                && else_left.Mir.node = Mir.Variable let_decl.Mir.let_name
            | _ -> false)
        | _ -> false)
    | _ -> false);
  let guard_match_block =
    Mir.ssa_rename_block
      (List.map
         (fun statement -> Mir.of_hir_statement (Hir.lower_statement statement))
         [
           Ast.Let
             {
               let_name = "x";
               let_type = None;
               let_value = Ast.Literal (Ast.IntLiteral "1");
               let_mutable = true;
               let_recursive = false;
               let_span = None;
             };
           Ast.Expr
             (Ast.Match
                ( Ast.Variable "v",
                  [
                    {
                      pattern =
                        Ast.ConstructorPattern
                          ("Some", [ Ast.VariablePattern "a" ]);
                      guard =
                        Some
                          (Ast.Match
                             ( Ast.Variable "z",
                               [
                                 {
                                   pattern = Ast.AnyPattern;
                                   guard = None;
                                   body =
                                     [
                                       Ast.Assign
                                         ( "x",
                                           Ast.Literal (Ast.IntLiteral "2"),
                                           None );
                                       Ast.Expr
                                         (Ast.Binary
                                            ( Ast.Greater,
                                              Ast.Variable "a",
                                              Ast.Literal (Ast.IntLiteral "0")
                                            ));
                                     ];
                                   span = None;
                                 };
                               ] ));
                      body = [ Ast.Expr (Ast.Variable "x") ];
                      span = None;
                    };
                  ] ));
           Ast.Expr (Ast.Variable "x");
         ])
  in
  check "MIR SSA case guard nested match materializes join threaded to body"
    (match guard_match_block with
    | [
     Mir.Let let_decl;
     Mir.Let join_decl;
     Mir.Expr match_expression;
     Mir.Phi phi;
     Mir.Expr use_expression;
    ] -> (
        match match_expression.Mir.node with
        | Mir.Match (_, [ case ]) -> (
            match (case.Mir.guard, case.Mir.body) with
            | ( Some guard,
                [
                  Mir.Let _temp;
                  Mir.Assign (copy_target, copy_value, _);
                  Mir.Expr _temp_use;
                ] ) -> (
                match guard.Mir.node with
                | Mir.Try (guard_body, []) -> (
                    match guard_body with
                    | [
                     Mir.Let guard_join;
                     Mir.Phi nested_phi;
                     Mir.Expr _guard_expr;
                    ] ->
                        guard_join.Mir.let_value.Mir.node
                        = Mir.Variable let_decl.Mir.let_name
                        && nested_phi.Mir.phi_target = guard_join.Mir.let_name
                        && copy_target = join_decl.Mir.let_name
                        && copy_value.Mir.node
                           = Mir.Variable guard_join.Mir.let_name
                        && phi.Mir.phi_target = join_decl.Mir.let_name
                        && phi.Mir.phi_inputs
                           = [ ("case1", guard_join.Mir.let_name) ]
                        && use_expression.Mir.node
                           = Mir.Variable join_decl.Mir.let_name
                    | _ -> false)
                | _ -> false)
            | _ -> false)
        | _ -> false)
    | _ -> false);
  let guard_fallthrough_block =
    Mir.ssa_rename_block
      (List.map
         (fun statement -> Mir.of_hir_statement (Hir.lower_statement statement))
         [
           Ast.Let
             {
               let_name = "x";
               let_type = None;
               let_value = Ast.Literal (Ast.IntLiteral "1");
               let_mutable = true;
               let_recursive = false;
               let_span = None;
             };
           Ast.Expr
             (Ast.Match
                ( Ast.Variable "v",
                  [
                    {
                      pattern =
                        Ast.ConstructorPattern
                          ("Some", [ Ast.VariablePattern "a" ]);
                      guard =
                        Some
                          (Ast.Match
                             ( Ast.Variable "z",
                               [
                                 {
                                   pattern = Ast.AnyPattern;
                                   guard = None;
                                   body =
                                     [
                                       Ast.Assign
                                         ( "x",
                                           Ast.Literal (Ast.IntLiteral "2"),
                                           None );
                                       Ast.Expr
                                         (Ast.Binary
                                            ( Ast.Greater,
                                              Ast.Variable "a",
                                              Ast.Literal (Ast.IntLiteral "0")
                                            ));
                                     ];
                                   span = None;
                                 };
                               ] ));
                      body = [ Ast.Expr (Ast.Variable "x") ];
                      span = None;
                    };
                    {
                      pattern = Ast.AnyPattern;
                      guard = None;
                      body = [ Ast.Expr (Ast.Variable "x") ];
                      span = None;
                    };
                  ] ));
           Ast.Expr (Ast.Variable "x");
         ])
  in
  check "MIR SSA guard assigns fall through to later cases"
    (match guard_fallthrough_block with
    | [
     Mir.Let let_decl;
     Mir.Let join_decl;
     Mir.Expr match_expression;
     Mir.Phi phi;
     Mir.Expr use_expression;
    ] -> (
        match match_expression.Mir.node with
        | Mir.Match (_, [ first_case; second_case ]) -> (
            match (first_case.Mir.guard, second_case.Mir.body) with
            | ( Some guard,
                [
                  Mir.Let _temp;
                  Mir.Assign (copy_target, copy_value, _);
                  Mir.Expr _temp_use;
                ] ) -> (
                match guard.Mir.node with
                | Mir.Try (guard_body, []) -> (
                    match guard_body with
                    | [
                     Mir.Let guard_join;
                     Mir.Phi _nested_phi;
                     Mir.Expr _guard_expr;
                    ] ->
                        guard_join.Mir.let_value.Mir.node
                        = Mir.Variable let_decl.Mir.let_name
                        && copy_target = join_decl.Mir.let_name
                        && copy_value.Mir.node
                           = Mir.Variable guard_join.Mir.let_name
                        && phi.Mir.phi_target = join_decl.Mir.let_name
                        && phi.Mir.phi_inputs
                           = [
                               ("case1", guard_join.Mir.let_name);
                               ("case2", guard_join.Mir.let_name);
                             ]
                        && use_expression.Mir.node
                           = Mir.Variable join_decl.Mir.let_name
                    | _ -> false)
                | _ -> false)
            | _ -> false)
        | _ -> false)
    | _ -> false);
  let default_closure_block =
    Mir.ssa_rename_block
      (List.map
         (fun statement -> Mir.of_hir_statement (Hir.lower_statement statement))
         [
           Ast.Let
             {
               let_name = "x";
               let_type = None;
               let_value = Ast.Literal (Ast.IntLiteral "1");
               let_mutable = true;
               let_recursive = false;
               let_span = None;
             };
           Ast.Expr
             (Ast.Closure
                {
                  closure_params =
                    [
                      ( "p",
                        Ast.Int,
                        Some
                          (Ast.Binary
                             ( Ast.Add,
                               Ast.Match
                                 ( Ast.Variable "z",
                                   [
                                     {
                                       pattern = Ast.AnyPattern;
                                       guard = None;
                                       body =
                                         [
                                           Ast.Assign
                                             ( "x",
                                               Ast.Literal (Ast.IntLiteral "2"),
                                               None );
                                           Ast.Expr
                                             (Ast.Literal (Ast.IntLiteral "10"));
                                         ];
                                       span = None;
                                     };
                                   ] ),
                               Ast.Variable "x" )) );
                    ];
                  closure_return = Some Ast.Int;
                  closure_body = [ Ast.Return (Some (Ast.Variable "p"), None) ];
                  closure_captures = [];
                });
         ])
  in
  check "MIR SSA closure default nested match materializes join"
    (match default_closure_block with
    | [ Mir.Let let_decl; Mir.Expr closure_expression ] -> (
        match closure_expression.Mir.node with
        | Mir.Closure closure -> (
            match closure.Mir.closure_params with
            | [ (_, _, Some default) ] -> (
                match default.Mir.node with
                | Mir.Try (default_body, []) -> (
                    match default_body with
                    | [ Mir.Let join_decl; Mir.Phi _phi; Mir.Expr default_expr ]
                      -> (
                        match default_expr.Mir.node with
                        | Mir.Binary (_, _, right) ->
                            join_decl.Mir.let_value.Mir.node
                            = Mir.Variable let_decl.Mir.let_name
                            && right.Mir.node
                               = Mir.Variable join_decl.Mir.let_name
                        | _ -> false)
                    | _ -> false)
                | _ -> false)
            | _ -> false)
        | _ -> false)
    | _ -> false);
  let block =
    List.map Hir.lower_statement
      [
        Ast.Expr (print_call "1");
        Ast.Expr (Ast.Closure closure);
        Ast.Expr (Ast.Match (Ast.Variable "x", [ match_case ]));
        Ast.Expr (Ast.Raise (Ast.Variable "x"));
        Ast.Expr
          (Ast.TryFinally
             ( [ Ast.Expr (print_call "2") ],
               [ match_case ],
               [ Ast.Expr (print_call "3") ] ));
        Ast.Return (Some (Ast.Variable "x"), None);
      ]
  in
  check "MIR full checked block roundtrip + evaluation order"
    (List.map Mir.to_hir_mir_statement (Mir.lower_block block) = block);
  check "MIR matching conversion"
    (Mir.to_hir_mir_case (Mir.lower_case (Hir.lower_case match_case))
    = Hir.lower_case match_case);
  check "MIR closure conversion"
    (Mir.to_hir_mir_closure_decl (Mir.lower_closure (Hir.lower_closure closure))
    = Hir.lower_closure closure)
