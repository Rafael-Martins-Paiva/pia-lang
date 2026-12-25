module Ast = Pia__Ast
module Hir = Pia__Hir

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
    Ast.closure_type_params = [];
    Ast.closure_type_param_constraints = [];
    Ast.closure_type_param_constraint_args = [];
    closure_params = [ ("x", Ast.Int, Some (Ast.Literal (Ast.IntLiteral "1"))) ];
    closure_mutable_params = [];
    closure_return = Some Ast.Int;
    closure_body = [ Ast.Return (Some (Ast.Variable "x"), None) ];
    closure_captures = [];
  }

let expression_roundtrip name expression =
  let lowered = Hir.lower expression in
  check name
    (Pia__Mir_convert.to_hir_mir_expression
       (Pia__Mir_mono.lower_expression lowered)
    = lowered)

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
  check name
    (Pia__Mir_convert.to_hir_mir_statement
       (Pia__Mir_mono.lower_statement lowered)
    = lowered)

let () =
  let short_circuit_and =
    Ast.Binary (Ast.And, Ast.Variable "left", Ast.Variable "right")
  in
  let short_circuit_or =
    Ast.Binary (Ast.Or, Ast.Variable "left", Ast.Variable "right")
  in
  let lowered_and =
    Pia__Mir_mono.lower_expression (Hir.lower short_circuit_and)
  in
  let lowered_or =
    Pia__Mir_mono.lower_expression (Hir.lower short_circuit_or)
  in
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
  let conditional_order =
    Pia__Mir_analysis.evaluation_order (Hir.lower conditional)
  in
  let binary_order = Pia__Mir_analysis.evaluation_order (Hir.lower binary) in
  let matching_order =
    Pia__Mir_analysis.evaluation_order (Hir.lower matching)
  in
  let closure_order =
    Pia__Mir_analysis.evaluation_order (Hir.lower closure_expression)
  in
  let exception_finalizer_order =
    Pia__Mir_analysis.evaluation_order (Hir.lower exception_finalizer)
  in
  let call_order =
    Pia__Mir_analysis.evaluation_order (Hir.lower (print_call "1"))
  in
  check "MIR evaluation order + calls"
    (before Pia__Mir_types.Call_callee Pia__Mir_types.Call_argument call_order);
  check "MIR rewrites `and` to short-circuit conditional"
    (match lowered_and.node with
    | Pia__Mir_types.Conditional (left, right, otherwise) ->
        left.node = Pia__Mir_types.Variable "left"
        && right.node = Pia__Mir_types.Variable "right"
        && otherwise.node = Pia__Mir_types.Literal (Ast.BoolLiteral false)
    | _ -> false);
  check "MIR rewrites `or` to short-circuit conditional"
    (match lowered_or.node with
    | Pia__Mir_types.Conditional (left, otherwise, right) ->
        left.node = Pia__Mir_types.Variable "left"
        && right.node = Pia__Mir_types.Variable "right"
        && otherwise.node = Pia__Mir_types.Literal (Ast.BoolLiteral true)
    | _ -> false);
  check "MIR binary evaluation order"
    (before Pia__Mir_types.Binary_left Pia__Mir_types.Binary_right binary_order);
  check "MIR conditional evaluation order"
    (before Pia__Mir_types.Conditional_condition Pia__Mir_types.Conditional_then
       conditional_order
    && before Pia__Mir_types.Conditional_then Pia__Mir_types.Conditional_else
         conditional_order);
  check "MIR matching evaluation order + case guard"
    (before Pia__Mir_types.Match_scrutinee Pia__Mir_types.Match_guard
       matching_order
    && before Pia__Mir_types.Match_guard Pia__Mir_types.Match_body
         matching_order);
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
  let expanded_cases =
    Pia__Mir_mono.lower_cases [ Hir.lower_case or_pattern_case ]
  in
  check "MIR matching OR-pattern expansion + nested shared cases"
    (List.length expanded_cases = 3
    && List.for_all
         (fun (case : Pia__Mir_types.mir_case) ->
           match case.pattern with Ast.OrPattern _ -> false | _ -> true)
         expanded_cases);
  check "MIR recursive lowering preserves evaluation-order event streams"
    (Pia__Mir_analysis.evaluation_order
       (Pia__Mir_convert.to_hir_mir_expression
          (Pia__Mir_mono.lower_expression (Hir.lower conditional)))
     = conditional_order
    && Pia__Mir_analysis.evaluation_order
         (Pia__Mir_convert.to_hir_mir_expression
            (Pia__Mir_mono.lower_expression (Hir.lower matching)))
       = matching_order
    && Pia__Mir_analysis.evaluation_order
         (Pia__Mir_convert.to_hir_mir_expression
            (Pia__Mir_mono.lower_expression (Hir.lower closure_expression)))
       = closure_order
    && Pia__Mir_analysis.evaluation_order
         (Pia__Mir_convert.to_hir_mir_expression
            (Pia__Mir_mono.lower_expression (Hir.lower exception_finalizer)))
       = exception_finalizer_order);
  check "MIR closure evaluation order + body"
    (before Pia__Mir_types.Closure_default Pia__Mir_types.Closure_body
       closure_order);
  check "MIR exception evaluation order"
    (has Pia__Mir_types.Exception_value
       (Pia__Mir_analysis.evaluation_order
          (Hir.lower (Ast.Raise (Ast.Variable "x")))));
  check "MIR try + finalizer evaluation order + matching"
    (has Pia__Mir_types.Try_body exception_finalizer_order
    && has Pia__Mir_types.Try_case exception_finalizer_order
    && before Pia__Mir_types.Try_body Pia__Mir_types.Finalizer
         exception_finalizer_order
    && has Pia__Mir_types.Try_guard exception_finalizer_order);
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
    Pia__Mir_mono.lower_expression
      (Hir.lower
         (Ast.TryFinally
            ( [ Ast.Expr (print_call "1") ],
              [ or_pattern_case ],
              [ Ast.Expr (print_call "3") ] )))
  in
  check "MIR exception + finalizer matching OR expansion"
    (match exception_finalizer_or.node with
    | Pia__Mir_types.TryFinally (_, cases, _) -> List.length cases = 3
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
  let lowered_elif = Pia__Mir_mono.lower_statement elif_statement in
  check "MIR normalizes elif chains to nested if/else preserving order"
    (match lowered_elif with
    | Pia__Mir_types.If outer
      when outer.Pia__Mir_types.elifs = []
           && outer.Pia__Mir_types.condition.Pia__Mir_types.node
              = Pia__Mir_types.Variable "x" -> (
        match outer.Pia__Mir_types.else_body with
        | Some [ Pia__Mir_types.If nested ]
          when nested.Pia__Mir_types.elifs = []
               && nested.Pia__Mir_types.condition.Pia__Mir_types.node
                  = Pia__Mir_types.Variable "y" -> (
            match nested.Pia__Mir_types.else_body with
            | Some [ Pia__Mir_types.If deepest ]
              when deepest.Pia__Mir_types.elifs = []
                   && deepest.Pia__Mir_types.condition.Pia__Mir_types.node
                      = Pia__Mir_types.Variable "z" -> (
                match deepest.Pia__Mir_types.else_body with
                | Some [ _ ] -> true
                | _ -> false)
            | _ -> false)
        | _ -> false)
    | _ -> false);
  let for_block =
    Pia__Mir_mono.lower_block
      [
        Hir.lower_statement
          (Ast.For
             ("item", Ast.Variable "items", [ Ast.Expr (print_call "1") ], None));
      ]
  in
  check
    "MIR desugars for to let list/index + while(index < len(list)) + increment \
     before body"
    (match for_block with
    | [
     Pia__Mir_types.Let list_decl;
     Pia__Mir_types.Let index_decl;
     Pia__Mir_types.While (condition, body, _);
    ] -> (
        (match list_decl.Pia__Mir_types.let_value.Pia__Mir_types.node with
        | Pia__Mir_types.Call
            ( {
                Pia__Mir_types.node = Pia__Mir_types.Variable "pia_iter_items";
                _;
              },
              [ argument ] ) ->
            argument.Pia__Mir_types.value.Pia__Mir_types.node
            = Pia__Mir_types.Variable "items"
        | _ -> false)
        && index_decl.Pia__Mir_types.let_mutable
        && index_decl.Pia__Mir_types.let_value.Pia__Mir_types.node
           = Pia__Mir_types.Literal (Ast.IntLiteral "0")
        && (match condition.Pia__Mir_types.node with
           | Pia__Mir_types.Binary
               ( Ast.Less,
                 index,
                 {
                   Pia__Mir_types.node =
                     Pia__Mir_types.Call (callee, [ argument ]);
                   _;
                 } ) ->
               index.Pia__Mir_types.node
               = Pia__Mir_types.Variable index_decl.Pia__Mir_types.let_name
               && callee.Pia__Mir_types.node = Pia__Mir_types.Variable "len"
               && argument.Pia__Mir_types.value.Pia__Mir_types.node
                  = Pia__Mir_types.Variable list_decl.Pia__Mir_types.let_name
           | _ -> false)
        &&
        match body with
        | [
         Pia__Mir_types.Expr
           {
             Pia__Mir_types.node =
               Pia__Mir_types.Call
                 ( {
                     Pia__Mir_types.node =
                       Pia__Mir_types.Variable "pia_gc_safepoint";
                     _;
                   },
                   [] );
             _;
           };
         Pia__Mir_types.Let item_decl;
         Pia__Mir_types.Assign (assign_name, increment, _);
         Pia__Mir_types.Expr _;
        ] -> (
            item_decl.Pia__Mir_types.let_name = "item"
            && item_decl.Pia__Mir_types.let_value.Pia__Mir_types.node
               = (Pia__Mir_mono.lower_expression
                    (Hir.lower
                       (Ast.Index
                          ( Ast.Variable list_decl.Pia__Mir_types.let_name,
                            Ast.Variable index_decl.Pia__Mir_types.let_name ))))
                   .Pia__Mir_types.node
            && assign_name = index_decl.Pia__Mir_types.let_name
            &&
            match increment.Pia__Mir_types.node with
            | Pia__Mir_types.Binary (Ast.Add, index, _)
              when index.Pia__Mir_types.node
                   = Pia__Mir_types.Variable index_decl.Pia__Mir_types.let_name
              ->
                true
            | _ -> false)
        | _ -> false)
    | _ -> false);
  let nested_for_block =
    Pia__Mir_mono.lower_block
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
     Pia__Mir_types.Let outer_list;
     Pia__Mir_types.Let outer_index;
     Pia__Mir_types.While
       ( _,
         [
           Pia__Mir_types.Expr _;
           Pia__Mir_types.Let _outer_item;
           Pia__Mir_types.Assign (outer_assign_name, _, _);
           Pia__Mir_types.Let inner_list;
           Pia__Mir_types.Let inner_index;
           Pia__Mir_types.While (inner_condition, _inner_body, _);
         ],
         _ );
    ] -> (
        outer_list.Pia__Mir_types.let_name <> inner_list.Pia__Mir_types.let_name
        && outer_index.Pia__Mir_types.let_name
           <> inner_index.Pia__Mir_types.let_name
        && outer_assign_name = outer_index.Pia__Mir_types.let_name
        &&
        match inner_condition.Pia__Mir_types.node with
        | Pia__Mir_types.Binary (Ast.Less, index, _) ->
            index.Pia__Mir_types.node
            = Pia__Mir_types.Variable inner_index.Pia__Mir_types.let_name
        | _ -> false)
    | _ -> false);
  let anf_binary_block =
    Pia__Mir_mono.lower_block
      [
        Hir.lower_statement
          (Ast.Expr (Ast.Binary (Ast.Add, print_call "1", print_call "2")));
      ]
  in
  check
    "MIR evaluation-order normalization binds binary operands in source order"
    (match anf_binary_block with
    | [
     Pia__Mir_types.Let left_decl;
     Pia__Mir_types.Let right_decl;
     Pia__Mir_types.Expr expression;
    ] -> (
        left_decl.Pia__Mir_types.let_name <> right_decl.Pia__Mir_types.let_name
        && left_decl.Pia__Mir_types.let_value.Pia__Mir_types.node
           = (Pia__Mir_mono.lower_expression (Hir.lower (print_call "1")))
               .Pia__Mir_types.node
        && right_decl.Pia__Mir_types.let_value.Pia__Mir_types.node
           = (Pia__Mir_mono.lower_expression (Hir.lower (print_call "2")))
               .Pia__Mir_types.node
        &&
        match expression.Pia__Mir_types.node with
        | Pia__Mir_types.Binary (Ast.Add, left, right) ->
            left.Pia__Mir_types.node
            = Pia__Mir_types.Variable left_decl.Pia__Mir_types.let_name
            && right.Pia__Mir_types.node
               = Pia__Mir_types.Variable right_decl.Pia__Mir_types.let_name
        | _ -> false)
    | _ -> false);
  let anf_call_block =
    Pia__Mir_mono.lower_block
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
    | [
     Pia__Mir_types.Let first_decl;
     Pia__Mir_types.Let second_decl;
     Pia__Mir_types.Expr expression;
    ] -> (
        first_decl.Pia__Mir_types.let_name
        <> second_decl.Pia__Mir_types.let_name
        && first_decl.Pia__Mir_types.let_value.Pia__Mir_types.node
           = (Pia__Mir_mono.lower_expression (Hir.lower (print_call "1")))
               .Pia__Mir_types.node
        && second_decl.Pia__Mir_types.let_value.Pia__Mir_types.node
           = (Pia__Mir_mono.lower_expression (Hir.lower (print_call "2")))
               .Pia__Mir_types.node
        &&
        match expression.Pia__Mir_types.node with
        | Pia__Mir_types.Call (callee, [ first; second ]) ->
            callee.Pia__Mir_types.node = Pia__Mir_types.Variable "f"
            && first.Pia__Mir_types.name = None
            && first.Pia__Mir_types.value.Pia__Mir_types.node
               = Pia__Mir_types.Variable first_decl.Pia__Mir_types.let_name
            && second.Pia__Mir_types.name = Some "label"
            && second.Pia__Mir_types.value.Pia__Mir_types.node
               = Pia__Mir_types.Variable second_decl.Pia__Mir_types.let_name
        | _ -> false)
    | _ -> false);
  let anf_complex_callee_block =
    Pia__Mir_mono.lower_block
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
    | [
     Pia__Mir_types.Let callee_decl;
     Pia__Mir_types.Let argument_decl;
     Pia__Mir_types.Expr expression;
    ] -> (
        callee_decl.Pia__Mir_types.let_name
        <> argument_decl.Pia__Mir_types.let_name
        && callee_decl.Pia__Mir_types.let_value.Pia__Mir_types.node
           = (Pia__Mir_mono.lower_expression (Hir.lower (print_call "1")))
               .Pia__Mir_types.node
        && argument_decl.Pia__Mir_types.let_value.Pia__Mir_types.node
           = (Pia__Mir_mono.lower_expression (Hir.lower (print_call "2")))
               .Pia__Mir_types.node
        &&
        match expression.Pia__Mir_types.node with
        | Pia__Mir_types.CallIndirect (callee, [ argument ]) ->
            callee.Pia__Mir_types.node
            = Pia__Mir_types.Variable callee_decl.Pia__Mir_types.let_name
            && argument.Pia__Mir_types.value.Pia__Mir_types.node
               = Pia__Mir_types.Variable argument_decl.Pia__Mir_types.let_name
        | _ -> false)
    | _ -> false);
  let anf_index_assign_block =
    Pia__Mir_mono.lower_block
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
     Pia__Mir_types.Let index_decl;
     Pia__Mir_types.Let value_decl;
     Pia__Mir_types.IndexAssign (name, index, value, _);
    ] ->
        name = "xs"
        && index_decl.Pia__Mir_types.let_value.Pia__Mir_types.node
           = (Pia__Mir_mono.lower_expression (Hir.lower (print_call "1")))
               .Pia__Mir_types.node
        && value_decl.Pia__Mir_types.let_value.Pia__Mir_types.node
           = (Pia__Mir_mono.lower_expression (Hir.lower (print_call "2")))
               .Pia__Mir_types.node
        && index.Pia__Mir_types.node
           = Pia__Mir_types.Variable index_decl.Pia__Mir_types.let_name
        && value.Pia__Mir_types.node
           = Pia__Mir_types.Variable value_decl.Pia__Mir_types.let_name
    | _ -> false);
  let capture_closure : Ast.closure_decl =
    {
      Ast.closure_type_params = [];
      Ast.closure_type_param_constraints = [];
      Ast.closure_type_param_constraint_args = [];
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
      closure_mutable_params = [];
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
    Pia__Mir_mono.lower_closure (Hir.lower_closure capture_closure)
  in
  check
    "MIR closure conversion canonicalizes checker captures and keeps only used \
     captures in the lowered environment"
    (Pia__Mir_convert.closure_captures (Hir.lower_closure capture_closure)
     = [ "__pia_dict_Ordered_T"; "seed"; "z" ]
    && lowered_capture_closure.Pia__Mir_types.closure_captures = [ "seed" ]
    && Pia__Mir_analysis.closure_environment
         ~dictionary_captures:[ "__pia_dict_Ordered_T" ] lowered_capture_closure
       = [ "seed" ]
    && (match lowered_capture_closure.Pia__Mir_types.closure_params with
       | [ (_, _, Some default) ] -> (
           match default.Pia__Mir_types.node with
           | Pia__Mir_types.Conditional _ -> true
           | _ -> false)
       | _ -> false)
    &&
    match lowered_capture_closure.Pia__Mir_types.closure_body with
    | [ Pia__Mir_types.Return (Some expression, _) ] -> (
        match expression.Pia__Mir_types.node with
        | Pia__Mir_types.Binary (Ast.Add, _, _) -> true
        | _ -> false)
    | _ -> false);
  let nested_capture_closure : Ast.closure_decl =
    {
      Ast.closure_type_params = [];
      Ast.closure_type_param_constraints = [];
      Ast.closure_type_param_constraint_args = [];
      closure_params = [ ("x", Ast.Int, None) ];
      closure_mutable_params = [];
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
                    Ast.closure_type_params = [];
                    Ast.closure_type_param_constraints = [];
                    Ast.closure_type_param_constraint_args = [];
                    closure_params = [ ("y", Ast.Int, None) ];
                    closure_mutable_params = [];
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
    Pia__Mir_mono.lower_closure (Hir.lower_closure nested_capture_closure)
  in
  check
    "MIR closure environment respects param/let/pattern shadowing, nested \
     closures and used dictionary captures"
    (Pia__Mir_analysis.closure_environment lowered_nested_capture_closure
     = [ "seed"; "z" ]
    && Pia__Mir_analysis.closure_environment
         ~dictionary_captures:[ "__pia_dict_Ordered_T" ]
         lowered_nested_capture_closure
       = [ "__pia_dict_Ordered_T"; "seed"; "z" ]
    && lowered_nested_capture_closure.Pia__Mir_types.closure_captures
       = [ "seed"; "z" ]
    &&
    match lowered_nested_capture_closure.Pia__Mir_types.closure_body with
    | _ :: Pia__Mir_types.Let nested_decl :: _ -> (
        match nested_decl.Pia__Mir_types.let_value.Pia__Mir_types.node with
        | Pia__Mir_types.Closure nested_lowered ->
            nested_lowered.Pia__Mir_types.closure_captures = [ "z" ]
        | _ -> false)
    | _ -> false);
  let generic_capture_closure : Ast.closure_decl =
    {
      Ast.closure_type_params = [];
      Ast.closure_type_param_constraints = [];
      Ast.closure_type_param_constraint_args = [];
      closure_params =
        [
          ("value", Ast.Named "T", Some (Ast.Variable "seed"));
          ("items", Ast.ListOf (Ast.Named "T"), None);
        ];
      closure_mutable_params = [];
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
    Pia__Mir_mono.convert_closure
      ~dictionary_captures:[ "__pia_dict_Ordered_T" ]
      (Hir.lower_closure generic_capture_closure)
  in
  check
    "MIR converted closure erases generic param types and carries explicit \
     environment"
    (List.map
       (fun param -> param.Pia__Mir_types.name)
       converted_generic.Pia__Mir_types.params
     = [ "value"; "items" ]
    && (match converted_generic.Pia__Mir_types.params with
       | first :: _ -> (
           match first.Pia__Mir_types.default with
           | Some default ->
               default.Pia__Mir_types.node = Pia__Mir_types.Variable "seed"
           | None -> false)
       | [] -> false)
    && converted_generic.Pia__Mir_types.environment
       = [ "__pia_dict_Ordered_T"; "seed" ]
    && Pia__Mir_mono.converted_environment converted_generic
       = converted_generic.Pia__Mir_types.environment
    &&
    let hir = Pia__Mir_mono.to_hir_converted_closure converted_generic in
    hir.Hir.closure_captures = converted_generic.Pia__Mir_types.environment
    && List.map (fun (_, ty, _) -> ty) hir.Hir.closure_params
       = [ Ast.Unit; Ast.Unit ]
    && hir.Hir.closure_return = None);
  let converted_nested_outer =
    Pia__Mir_mono.convert_closure
      ~dictionary_captures:[ "__pia_dict_Ordered_T" ]
      (Hir.lower_closure nested_capture_closure)
  in
  check "MIR converted closure preserves nested converted environments"
    (converted_nested_outer.Pia__Mir_types.environment
     = [ "__pia_dict_Ordered_T"; "seed"; "z" ]
    &&
    match converted_nested_outer.Pia__Mir_types.body with
    | _ :: Pia__Mir_types.Let nested_decl :: _ -> (
        match nested_decl.Pia__Mir_types.let_value.Pia__Mir_types.node with
        | Pia__Mir_types.Closure nested_mir ->
            let nested_converted =
              Pia__Mir_mono.convert_closure
                (Pia__Mir_convert.to_hir_mir_closure_decl nested_mir)
            in
            nested_converted.Pia__Mir_types.environment = [ "z" ]
            && List.map
                 (fun param -> param.Pia__Mir_types.name)
                 nested_converted.Pia__Mir_types.params
               = [ "y" ]
        | _ -> false)
    | _ -> false);
  let dedicated_preserved_ast =
    Ast.TryFinally
      ( [ Ast.Expr (Ast.Closure closure); Ast.Expr (print_call "1") ],
        [ or_pattern_case ],
        [ Ast.Expr (print_call "3") ] )
  in
  let dedicated =
    Pia__Mir_mono.lower_expression (Hir.lower dedicated_preserved_ast)
  in
  check
    "MIR dedicated types preserve matching/closures/exceptions/finalizers \
     through checked HIR lowering"
    ((match dedicated.Pia__Mir_types.node with
     | Pia__Mir_types.TryFinally (body, cases, finalizer) -> (
         List.length cases = 3
         && List.length finalizer = 1
         &&
         match body with
         | Pia__Mir_types.Expr closure_expression :: _ -> (
             match closure_expression.Pia__Mir_types.node with
             | Pia__Mir_types.Closure _ -> true
             | _ -> false)
         | _ -> false)
     | _ -> false)
    && Pia__Mir_convert.to_hir_mir_expression dedicated
       = Pia__Mir_convert.to_hir_mir_expression
           (Pia__Mir_mono.lower_expression (Hir.lower dedicated_preserved_ast))
    );
  let dedicated_block =
    Pia__Mir_mono.lower_block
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
     | [
      Pia__Mir_types.Expr closure_expression; Pia__Mir_types.Expr try_expression;
     ] -> (
         (match closure_expression.Pia__Mir_types.node with
         | Pia__Mir_types.Closure _ -> true
         | _ -> false)
         &&
         match try_expression.Pia__Mir_types.node with
         | Pia__Mir_types.TryFinally (_, _, finalizer) ->
             List.length finalizer = 1
         | _ -> false)
     | _ -> false)
    && List.map Pia__Mir_convert.to_hir_mir_statement dedicated_block
       = List.map Pia__Mir_convert.to_hir_mir_statement
           (Pia__Mir_mono.lower_block
              (List.map Hir.lower_statement
                 [
                   Ast.Expr (Ast.Closure closure);
                   Ast.Expr
                     (Ast.TryFinally
                        ( [ Ast.Expr (print_call "2") ],
                          [ match_case ],
                          [ Ast.Expr (print_call "3") ] ));
                 ])));
  let typed_callee param_type : Pia__Mir_types.mir_expression =
    {
      type_ =
        Some
          (Pia__Check_types.TFunNamed
             ([ ("value", param_type, None) ], param_type));
      node = Pia__Mir_types.Variable "identity";
    }
  in
  let typed_call param_type literal : Pia__Mir_types.mir_expression =
    {
      type_ = Some param_type;
      node =
        Pia__Mir_types.Call
          ( typed_callee param_type,
            [
              {
                name = None;
                value =
                  {
                    type_ = Some param_type;
                    node = Pia__Mir_types.Literal literal;
                  };
              };
            ] );
    }
  in
  let typed_block =
    [
      Pia__Mir_types.Expr
        (typed_call Pia__Check_types.TInt (Ast.IntLiteral "1"));
      Pia__Mir_types.Expr
        (typed_call Pia__Check_types.TStr (Ast.StringLiteral "x"));
    ]
  in
  check "MIR monomorphization keys collect typed generic call instantiations"
    (Pia__Mir_mono.monomorphization_keys typed_block = [ "int"; "str" ]);
  let typed_value_block =
    [
      Pia__Mir_types.Expr
        {
          type_ = None;
          node =
            Pia__Mir_types.Call
              ( { type_ = None; node = Pia__Mir_types.Variable "apply" },
                [ { name = None; value = typed_callee Pia__Check_types.TInt } ]
              );
        };
    ]
  in
  check "MIR monomorphization collects typed function-value instantiations"
    (List.exists
       (fun (inst : Pia__Mir_mono.call_instantiation) ->
         inst.Pia__Mir_mono.callee = "identity"
         && inst.Pia__Mir_mono.argument_types = [ Pia__Check_types.TInt ])
       (Pia__Mir_mono.call_instantiations typed_value_block));
  let mono_resolver name types =
    if name = "identity" && types = [ Pia__Check_types.TInt ] then
      Some "main::identity__mono_int"
    else None
  in
  check "MIR rewrite_function_values rewrites typed function values"
    (match
       Pia__Mir_mono.rewrite_function_values mono_resolver typed_value_block
     with
    | [
     Pia__Mir_types.Expr { node = Pia__Mir_types.Call (_, [ argument ]); _ };
    ] ->
        argument.Pia__Mir_types.value.Pia__Mir_types.node
        = Pia__Mir_types.Variable "main::identity__mono_int"
    | _ -> false);
  check "MIR function-value instantiations exclude direct callees"
    (Pia__Mir_mono.function_value_instantiations typed_value_block <> []
    && Pia__Mir_mono.function_value_instantiations
         [
           Pia__Mir_types.Expr
             (typed_call Pia__Check_types.TInt (Ast.IntLiteral "1"));
         ]
       = []);
  check "MIR rewrite_function_values leaves direct call callees untouched"
    (match
       Pia__Mir_mono.rewrite_function_values mono_resolver
         [
           Pia__Mir_types.Expr
             (typed_call Pia__Check_types.TInt (Ast.IntLiteral "1"));
         ]
     with
    | [ Pia__Mir_types.Expr { node = Pia__Mir_types.Call (callee, _); _ } ] ->
        callee.Pia__Mir_types.node = Pia__Mir_types.Variable "identity"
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
      closure_type_params = [];
      closure_type_constraints = [];
      closure_type_constraint_args = [];
      closure_params =
        [ ("x", Ast.Int, None); ("f", Ast.Unit, Some typed_identity) ];
      closure_mutable_params = [];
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
    Pia__Mir_mono.convert_closure ~mono_resolver typed_closure
  in
  let converted_without_resolver =
    Pia__Mir_mono.convert_closure typed_closure
  in
  check "MIR convert_closure rewrites typed function values before erasure"
    ((match converted_with_resolver.Pia__Mir_types.body with
     | [ Pia__Mir_types.Return (Some returned, _) ] -> (
         match returned.Pia__Mir_types.node with
         | Pia__Mir_types.Call (_, [ argument ]) ->
             argument.Pia__Mir_types.value.Pia__Mir_types.node
             = Pia__Mir_types.Variable "main::identity__mono_int"
         | _ -> false)
     | _ -> false)
    && (match converted_with_resolver.Pia__Mir_types.params with
       | [ _; { Pia__Mir_types.default = Some default; _ } ] ->
           default.Pia__Mir_types.node
           = Pia__Mir_types.Variable "main::identity__mono_int"
       | _ -> false)
    &&
    match converted_without_resolver.Pia__Mir_types.body with
    | [ Pia__Mir_types.Return (Some returned, _) ] -> (
        match returned.Pia__Mir_types.node with
        | Pia__Mir_types.Call (_, [ argument ]) ->
            argument.Pia__Mir_types.value.Pia__Mir_types.node
            = Pia__Mir_types.Variable "identity"
        | _ -> false)
    | _ -> false);
  check "HIR Ast roundtrip preserves structure only (types stay on Hir)"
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
         (* Ast carries no types and to_ast no longer registers them in the
            identity table: after the roundtrip the structure survives but
            type_ annotations are gone by design. *)
         callee.Hir.type_ = None
         && argument.value.Hir.type_ = None
         && (match callee.Hir.node with
            | Hir.Variable "identity" -> true
            | _ -> false)
         &&
         match argument.value.Hir.node with
         | Hir.Literal (Ast.IntLiteral "1") -> true
         | _ -> false)
     | _ -> false);
  let complex_arg_block =
    Pia__Mir_mono.lower_block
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
     | [ Pia__Mir_types.Let temp_decl; Pia__Mir_types.Expr call_expression ]
       -> (
         match call_expression.Pia__Mir_types.node with
         | Pia__Mir_types.Call (_, [ { name = _; value = arg_value } ]) ->
             temp_decl.Pia__Mir_types.let_value.Pia__Mir_types.type_
             = Some (Pia__Check_types.TList Pia__Check_types.TInt)
             && arg_value.Pia__Mir_types.type_
                = Some (Pia__Check_types.TList Pia__Check_types.TInt)
         | _ -> false)
     | _ -> false)
    && List.exists
         (fun (inst : Pia__Mir_mono.call_instantiation) ->
           inst.Pia__Mir_mono.callee = "first"
           && inst.Pia__Mir_mono.argument_types
              = [ Pia__Check_types.TList Pia__Check_types.TInt ])
         (Pia__Mir_mono.call_instantiations complex_arg_block));
  let aliased_block : Pia__Mir_types.mir_block =
    [
      Pia__Mir_types.Let
        {
          let_name = "f";
          let_type = None;
          let_value =
            { type_ = None; node = Pia__Mir_types.Variable "identity" };
          let_mutable = false;
          let_recursive = false;
          let_span = None;
        };
      Pia__Mir_types.Expr
        {
          type_ = Some Pia__Check_types.TInt;
          node =
            Pia__Mir_types.Call
              ( {
                  type_ =
                    Some
                      (Pia__Check_types.TFun
                         ([ Pia__Check_types.TInt ], Pia__Check_types.TInt));
                  node = Pia__Mir_types.Variable "f";
                },
                [
                  {
                    name = None;
                    value =
                      {
                        type_ = Some Pia__Check_types.TInt;
                        node = Pia__Mir_types.Literal (Ast.IntLiteral "1");
                      };
                  };
                ] );
        };
    ]
  in
  check "MIR aliased function values collect instantiations from concrete uses"
    (List.mem
       ("identity", [ Pia__Check_types.TInt ])
       (Pia__Mir_mono.aliased_function_values aliased_block));
  check "MIR rewrite_aliased_function_values rewrites aliased let values"
    (match
       Pia__Mir_mono.rewrite_aliased_function_values mono_resolver aliased_block
     with
    | [ Pia__Mir_types.Let let_decl; Pia__Mir_types.Expr _ ] ->
        let_decl.Pia__Mir_types.let_value.Pia__Mir_types.node
        = Pia__Mir_types.Variable "main::identity__mono_int"
    | _ -> false);
  let erased_block = Pia__Mir_erase.erase_block_types typed_block in
  check "MIR type erasure removes all expression types preserving structure"
    (Pia__Mir_mono.monomorphization_keys erased_block = []
    && (match erased_block with
       | Pia__Mir_types.Expr first :: _ -> (
           match first.Pia__Mir_types.node with
           | Pia__Mir_types.Call (callee, [ argument ]) ->
               first.Pia__Mir_types.type_ = None
               && callee.Pia__Mir_types.type_ = None
               && argument.Pia__Mir_types.value.Pia__Mir_types.type_ = None
           | _ -> false)
       | _ -> false)
    && List.map
         (fun statement ->
           Hir.to_ast_statement
             (Pia__Mir_convert.to_hir_mir_statement statement))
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
    Pia__Mir_optimize.optimize_block
      (Pia__Mir_mono.lower_block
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
     Pia__Mir_types.Expr first_folded;
     Pia__Mir_types.Expr overflow_not_folded;
     Pia__Mir_types.Expr conditional_folded;
    ] ->
        first_folded.Pia__Mir_types.node
        = Pia__Mir_types.Literal (Ast.IntLiteral "5")
        && (match overflow_not_folded.Pia__Mir_types.node with
           | Pia__Mir_types.Binary (Ast.Add, _, _) -> true
           | _ -> false)
        && conditional_folded.Pia__Mir_types.node
           = Pia__Mir_types.Literal (Ast.IntLiteral "7")
    | _ -> false);
  let optimized_copy =
    Pia__Mir_optimize.optimize_block
      (Pia__Mir_mono.lower_block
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
                     Ast.closure_type_params = [];
                     Ast.closure_type_param_constraints = [];
                     Ast.closure_type_param_constraint_args = [];
                     closure_params = [];
                     closure_mutable_params = [];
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
     Pia__Mir_types.Let _;
     Pia__Mir_types.Expr substituted;
     Pia__Mir_types.Assign ("x", _, _);
     Pia__Mir_types.Expr after_assign;
     Pia__Mir_types.Expr closure_expression;
    ] -> (
        substituted.Pia__Mir_types.node
        = Pia__Mir_types.Literal (Ast.IntLiteral "6")
        && after_assign.Pia__Mir_types.node = Pia__Mir_types.Variable "x"
        &&
        match closure_expression.Pia__Mir_types.node with
        | Pia__Mir_types.Closure closure -> (
            match closure.Pia__Mir_types.closure_body with
            | [ Pia__Mir_types.Return (Some return_expression, _) ] ->
                return_expression.Pia__Mir_types.node
                = Pia__Mir_types.Variable "x"
            | _ -> false)
        | _ -> false)
    | _ -> false);
  let optimized_preserved =
    Pia__Mir_optimize.optimize_expression
      (Pia__Mir_mono.lower_expression (Hir.lower dedicated_preserved_ast))
  in
  check
    "MIR optimization preserves matching/closure/exception/finalizer structure"
    ((match optimized_preserved.Pia__Mir_types.node with
     | Pia__Mir_types.TryFinally (_, cases, finalizer) ->
         List.length cases = 3 && List.length finalizer = 1
     | _ -> false)
    && Hir.to_ast (Pia__Mir_convert.to_hir_mir_expression optimized_preserved)
       = Hir.to_ast
           (Pia__Mir_convert.to_hir_mir_expression
              (Pia__Mir_mono.lower_expression
                 (Hir.lower dedicated_preserved_ast))));
  let small_closure params captures body : Ast.expression =
    Ast.Closure
      {
        Ast.closure_type_params = [];
        Ast.closure_type_param_constraints = [];
        Ast.closure_type_param_constraint_args = [];
        closure_params = List.map (fun name -> (name, Ast.Int, None)) params;
        closure_mutable_params = [];
        closure_return = Some Ast.Int;
        closure_body = body;
        closure_captures = captures;
      }
  in
  let inline_subject statements =
    Pia__Mir_optimize.optimize_block
      (List.map
         (fun statement ->
           Pia__Mir_convert.of_hir_statement (Hir.lower_statement statement))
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
    | [ Pia__Mir_types.Let _; Pia__Mir_types.Expr inlined ] -> (
        match inlined.Pia__Mir_types.node with
        | Pia__Mir_types.Binary (Ast.Add, left, right) ->
            left.Pia__Mir_types.node = Pia__Mir_types.Variable "a"
            && right.Pia__Mir_types.node
               = Pia__Mir_types.Literal (Ast.IntLiteral "1")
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
    | [ Pia__Mir_types.Let _; Pia__Mir_types.Expr expr ] -> (
        match expr.Pia__Mir_types.node with
        | Pia__Mir_types.Call _ -> true
        | _ -> false)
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
    | [ Pia__Mir_types.Let _; Pia__Mir_types.Expr expr ] -> (
        match expr.Pia__Mir_types.node with
        | Pia__Mir_types.Call _ -> true
        | _ -> false)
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
    | [
     Pia__Mir_types.Let _; Pia__Mir_types.Assign _; Pia__Mir_types.Expr expr;
    ] -> (
        match expr.Pia__Mir_types.node with
        | Pia__Mir_types.Call _ -> true
        | _ -> false)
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
    | [ Pia__Mir_types.Let _; Pia__Mir_types.Expr expr ] -> (
        match expr.Pia__Mir_types.node with
        | Pia__Mir_types.Match (_, [ case ]) -> (
            match case.Pia__Mir_types.body with
            | [ Pia__Mir_types.Expr case_expr ] ->
                case_expr.Pia__Mir_types.node = Pia__Mir_types.Variable "x"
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
    | [ Pia__Mir_types.Let _; Pia__Mir_types.Expr expr ] -> (
        match expr.Pia__Mir_types.node with
        | Pia__Mir_types.Call _ -> true
        | _ -> false)
    | _ -> false);
  let named_body statements =
    List.map
      (fun statement ->
        Pia__Mir_convert.of_hir_statement (Hir.lower_statement statement))
      statements
  in
  let inc_body_expression =
    Pia__Mir_convert.of_hir_expression
      (Hir.lower
         (Ast.Binary
            (Ast.Add, Ast.Variable "x", Ast.Literal (Ast.IntLiteral "1"))))
  in
  let inc_candidate = ([ "x" ], inc_body_expression) in
  check "MIR single-return inline candidate accepts parameter-only body"
    (match
       Pia__Mir_inline_named.single_return_inline [ "x" ]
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
        match body.Pia__Mir_types.node with
        | Pia__Mir_types.Binary (Ast.Add, left, _) ->
            left.Pia__Mir_types.node = Pia__Mir_types.Variable "x"
        | _ -> false)
    | None -> false);
  check "MIR single-return inline candidate rejects free-variable body"
    (match
       Pia__Mir_inline_named.single_return_inline [ "x" ]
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
       Pia__Mir_inline_named.single_return_inline [ "x" ]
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
    Pia__Mir_inline_named.inline_named_calls ~current_module:"main"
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
    | [ Pia__Mir_types.Expr expr ] -> (
        match expr.Pia__Mir_types.node with
        | Pia__Mir_types.Binary (Ast.Add, left, right) ->
            left.Pia__Mir_types.node = Pia__Mir_types.Variable "a"
            && right.Pia__Mir_types.node
               = Pia__Mir_types.Literal (Ast.IntLiteral "1")
        | _ -> false)
    | _ -> false);
  check "MIR named inlining substitutes dotted cross-module call"
    (match named_call_block "Math.inc" (Ast.Variable "a") with
    | [ Pia__Mir_types.Expr expr ] -> (
        match expr.Pia__Mir_types.node with
        | Pia__Mir_types.Binary (Ast.Add, left, _) ->
            left.Pia__Mir_types.node = Pia__Mir_types.Variable "a"
        | _ -> false)
    | _ -> false);
  check "MIR named inlining respects local shadowing of function name"
    (match
       Pia__Mir_inline_named.inline_named_calls ~current_module:"main"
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
    | [ Pia__Mir_types.Let _; Pia__Mir_types.Expr expr ] -> (
        match expr.Pia__Mir_types.node with
        | Pia__Mir_types.Call _ -> true
        | _ -> false)
    | _ -> false);
  check "MIR named inlining refuses impure argument"
    (match named_call_block "inc" (Ast.Call (Ast.Variable "g", [])) with
    | [ Pia__Mir_types.Expr expr ] -> (
        match expr.Pia__Mir_types.node with
        | Pia__Mir_types.Call _ -> true
        | _ -> false)
    | _ -> false);
  let dce_block =
    Pia__Mir_dce.eliminate_dead_code
      (Pia__Mir_mono.lower_block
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
    | [
     Pia__Mir_types.Let used_decl;
     Pia__Mir_types.Expr _;
     Pia__Mir_types.Return (Some returned, _);
    ] ->
        used_decl.Pia__Mir_types.let_name = "used"
        && returned.Pia__Mir_types.node
           = Pia__Mir_types.Literal (Ast.IntLiteral "2")
    | _ -> false);
  let dce_capture_block =
    Pia__Mir_dce.eliminate_dead_code
      (Pia__Mir_mono.lower_block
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
                     Ast.closure_type_params = [];
                     Ast.closure_type_param_constraints = [];
                     Ast.closure_type_param_constraint_args = [];
                     closure_params = [];
                     closure_mutable_params = [];
                     closure_return = None;
                     closure_body =
                       [ Ast.Return (Some (Ast.Variable "x"), None) ];
                     closure_captures = [ "x" ];
                   }));
         ])
  in
  check "MIR dead-code elimination keeps lets captured by closures"
    (match dce_capture_block with
    | [ Pia__Mir_types.Let let_decl; Pia__Mir_types.Expr _ ] ->
        let_decl.Pia__Mir_types.let_name = "x"
    | _ -> false);
  let dce_try_block =
    Pia__Mir_dce.eliminate_dead_code
      (Pia__Mir_mono.lower_block
         [ Hir.lower_statement (Ast.Expr dedicated_preserved_ast) ])
  in
  check
    "MIR dead-code elimination preserves try/case/finalizer and closure \
     structure"
    (match dce_try_block with
    | [ Pia__Mir_types.Expr try_expression ] -> (
        match try_expression.Pia__Mir_types.node with
        | Pia__Mir_types.TryFinally (body, cases, finalizer) -> (
            List.length cases = 3
            && List.length finalizer = 1
            &&
            match body with
            | Pia__Mir_types.Expr closure_expression :: _ -> (
                match closure_expression.Pia__Mir_types.node with
                | Pia__Mir_types.Closure _ -> true
                | _ -> false)
            | _ -> false)
        | _ -> false)
    | _ -> false);
  let ssa_shadow_block =
    Pia__Mir_ssa.ssa_rename_block
      (Pia__Mir_mono.lower_block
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
     Pia__Mir_types.Let first_decl;
     Pia__Mir_types.Expr first_use;
     Pia__Mir_types.Let second_decl;
     Pia__Mir_types.Expr second_use;
    ] ->
        first_decl.Pia__Mir_types.let_name
        <> second_decl.Pia__Mir_types.let_name
        && first_use.Pia__Mir_types.node
           = Pia__Mir_types.Variable first_decl.Pia__Mir_types.let_name
        && second_use.Pia__Mir_types.node
           = Pia__Mir_types.Variable second_decl.Pia__Mir_types.let_name
    | _ -> false);
  let ssa_capture_block =
    Pia__Mir_ssa.ssa_rename_block
      (Pia__Mir_mono.lower_block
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
                     Ast.closure_type_params = [];
                     Ast.closure_type_param_constraints = [];
                     Ast.closure_type_param_constraint_args = [];
                     closure_params = [];
                     closure_mutable_params = [];
                     closure_return = None;
                     closure_body =
                       [ Ast.Return (Some (Ast.Variable "x"), None) ];
                     closure_captures = [ "x" ];
                   }));
         ])
  in
  check "MIR SSA-lite keeps captured let names unchanged"
    (match ssa_capture_block with
    | [ Pia__Mir_types.Let let_decl; Pia__Mir_types.Expr _ ] ->
        let_decl.Pia__Mir_types.let_name = "x"
    | _ -> false);
  let ssa_preserved =
    Pia__Mir_ssa.ssa_rename_expression
      (Pia__Mir_mono.lower_expression (Hir.lower dedicated_preserved_ast))
  in
  check "MIR SSA-lite preserves matching/closure/exception/finalizer structure"
    ((match ssa_preserved.Pia__Mir_types.node with
     | Pia__Mir_types.TryFinally (_, cases, finalizer) ->
         List.length cases = 3 && List.length finalizer = 1
     | _ -> false)
    && Hir.to_ast (Pia__Mir_convert.to_hir_mir_expression ssa_preserved)
       = Hir.to_ast
           (Pia__Mir_convert.to_hir_mir_expression
              (Pia__Mir_mono.lower_expression
                 (Hir.lower dedicated_preserved_ast))));
  let phi_if_block =
    Pia__Mir_ssa.ssa_rename_block
      (Pia__Mir_mono.lower_block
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
     Pia__Mir_types.Let let_decl;
     Pia__Mir_types.Let join_decl;
     Pia__Mir_types.If if_stmt;
     Pia__Mir_types.Phi phi;
     Pia__Mir_types.Expr use_expression;
    ] -> (
        match
          (if_stmt.Pia__Mir_types.then_body, if_stmt.Pia__Mir_types.else_body)
        with
        | ( [
              Pia__Mir_types.Let then_decl;
              Pia__Mir_types.Assign (then_target, then_value, _);
            ],
            Some
              [
                Pia__Mir_types.Let else_decl;
                Pia__Mir_types.Assign (else_target, else_value, _);
              ] ) ->
            join_decl.Pia__Mir_types.let_value.Pia__Mir_types.node
            = Pia__Mir_types.Variable let_decl.Pia__Mir_types.let_name
            && phi.Pia__Mir_types.phi_target = join_decl.Pia__Mir_types.let_name
            && phi.Pia__Mir_types.phi_inputs
               = [
                   ("then", then_decl.Pia__Mir_types.let_name);
                   ("else", else_decl.Pia__Mir_types.let_name);
                 ]
            && then_target = join_decl.Pia__Mir_types.let_name
            && then_value.Pia__Mir_types.node
               = Pia__Mir_types.Variable then_decl.Pia__Mir_types.let_name
            && else_target = join_decl.Pia__Mir_types.let_name
            && else_value.Pia__Mir_types.node
               = Pia__Mir_types.Variable else_decl.Pia__Mir_types.let_name
            && use_expression.Pia__Mir_types.node
               = Pia__Mir_types.Variable join_decl.Pia__Mir_types.let_name
        | _ -> false)
    | _ -> false);
  let phi_match_block =
    Pia__Mir_ssa.ssa_rename_block
      (Pia__Mir_mono.lower_block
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
     Pia__Mir_types.Let let_decl;
     Pia__Mir_types.Let join_decl;
     Pia__Mir_types.Expr match_expression;
     Pia__Mir_types.Phi phi;
     Pia__Mir_types.Expr use_expression;
    ] -> (
        match match_expression.Pia__Mir_types.node with
        | Pia__Mir_types.Match (_, [ first_case; second_case ]) -> (
            match
              (first_case.Pia__Mir_types.body, second_case.Pia__Mir_types.body)
            with
            | ( [
                  Pia__Mir_types.Let first_decl;
                  Pia__Mir_types.Assign (first_target, first_value, _);
                ],
                [
                  Pia__Mir_types.Let second_decl;
                  Pia__Mir_types.Assign (second_target, second_value, _);
                ] ) ->
                join_decl.Pia__Mir_types.let_value.Pia__Mir_types.node
                = Pia__Mir_types.Variable let_decl.Pia__Mir_types.let_name
                && phi.Pia__Mir_types.phi_target
                   = join_decl.Pia__Mir_types.let_name
                && phi.Pia__Mir_types.phi_inputs
                   = [
                       ("case1", first_decl.Pia__Mir_types.let_name);
                       ("case2", second_decl.Pia__Mir_types.let_name);
                     ]
                && first_target = join_decl.Pia__Mir_types.let_name
                && first_value.Pia__Mir_types.node
                   = Pia__Mir_types.Variable first_decl.Pia__Mir_types.let_name
                && second_target = join_decl.Pia__Mir_types.let_name
                && second_value.Pia__Mir_types.node
                   = Pia__Mir_types.Variable second_decl.Pia__Mir_types.let_name
                && use_expression.Pia__Mir_types.node
                   = Pia__Mir_types.Variable join_decl.Pia__Mir_types.let_name
            | _ -> false)
        | _ -> false)
    | _ -> false);
  let phi_try_block =
    Pia__Mir_ssa.ssa_rename_block
      (Pia__Mir_mono.lower_block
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
     Pia__Mir_types.Let let_decl;
     Pia__Mir_types.Let join_decl;
     Pia__Mir_types.Expr try_expression;
     Pia__Mir_types.Phi phi;
     Pia__Mir_types.Expr use_expression;
    ] -> (
        match try_expression.Pia__Mir_types.node with
        | Pia__Mir_types.TryFinally (try_body, cases, _finalizer) -> (
            match (try_body, cases) with
            | ( [
                  Pia__Mir_types.Assign (try_target, try_value, _);
                  Pia__Mir_types.Assign (try_copy_target, try_copy_value, _);
                ],
                [ case ] ) -> (
                match case.Pia__Mir_types.body with
                | [
                 Pia__Mir_types.Let case_decl;
                 Pia__Mir_types.Assign (case_target, case_value, _);
                ] ->
                    join_decl.Pia__Mir_types.let_value.Pia__Mir_types.node
                    = Pia__Mir_types.Variable let_decl.Pia__Mir_types.let_name
                    && try_target = let_decl.Pia__Mir_types.let_name
                    && try_copy_target = join_decl.Pia__Mir_types.let_name
                    && try_copy_value.Pia__Mir_types.node
                       = Pia__Mir_types.Variable
                           let_decl.Pia__Mir_types.let_name
                    && try_value.Pia__Mir_types.node
                       = Pia__Mir_types.Literal (Ast.IntLiteral "2")
                    && phi.Pia__Mir_types.phi_target
                       = join_decl.Pia__Mir_types.let_name
                    && phi.Pia__Mir_types.phi_inputs
                       = [
                           ("try", let_decl.Pia__Mir_types.let_name);
                           ("case1", case_decl.Pia__Mir_types.let_name);
                           ("finalizer", join_decl.Pia__Mir_types.let_name);
                         ]
                    && case_target = join_decl.Pia__Mir_types.let_name
                    && case_value.Pia__Mir_types.node
                       = Pia__Mir_types.Variable
                           case_decl.Pia__Mir_types.let_name
                    && use_expression.Pia__Mir_types.node
                       = Pia__Mir_types.Variable
                           join_decl.Pia__Mir_types.let_name
                | _ -> false)
            | _ -> false)
        | _ -> false)
    | _ -> false);
  let ssa_versioned_assign_block =
    Pia__Mir_ssa.ssa_rename_block
      (Pia__Mir_mono.lower_block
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
     Pia__Mir_types.Let first_decl;
     Pia__Mir_types.Let second_decl;
     Pia__Mir_types.Expr first_use;
     Pia__Mir_types.Let third_decl;
     Pia__Mir_types.Expr second_use;
    ] ->
        first_decl.Pia__Mir_types.let_name
        <> second_decl.Pia__Mir_types.let_name
        && second_decl.Pia__Mir_types.let_name
           <> third_decl.Pia__Mir_types.let_name
        && first_use.Pia__Mir_types.node
           = Pia__Mir_types.Variable second_decl.Pia__Mir_types.let_name
        && second_use.Pia__Mir_types.node
           = Pia__Mir_types.Variable third_decl.Pia__Mir_types.let_name
    | _ -> false);
  let ssa_captured_assign_block =
    Pia__Mir_ssa.ssa_rename_block
      (Pia__Mir_mono.lower_block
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
                     Ast.closure_type_params = [];
                     Ast.closure_type_param_constraints = [];
                     Ast.closure_type_param_constraint_args = [];
                     closure_params = [];
                     closure_mutable_params = [];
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
     Pia__Mir_types.Let let_decl;
     Pia__Mir_types.Assign (target, _, _);
     Pia__Mir_types.Expr _;
     Pia__Mir_types.Expr use_expression;
    ] ->
        let_decl.Pia__Mir_types.let_name = "x"
        && target = "x"
        && use_expression.Pia__Mir_types.node = Pia__Mir_types.Variable "x"
    | _ -> false);
  let phi_while_block =
    Pia__Mir_ssa.ssa_rename_block
      (Pia__Mir_mono.lower_block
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
     Pia__Mir_types.Let let_decl;
     Pia__Mir_types.Let phi_decl;
     Pia__Mir_types.Phi phi;
     Pia__Mir_types.While (condition, body, _);
     Pia__Mir_types.Expr use_expression;
    ] -> (
        match (condition.Pia__Mir_types.node, body) with
        | ( Pia__Mir_types.Binary
              (Ast.Less, { node = Pia__Mir_types.Variable condition_name; _ }, _),
            [
              Pia__Mir_types.Expr _;
              Pia__Mir_types.Let body_decl;
              Pia__Mir_types.Assign (copy_target, copy_value, _);
            ] ) ->
            phi_decl.Pia__Mir_types.let_value.Pia__Mir_types.node
            = Pia__Mir_types.Variable let_decl.Pia__Mir_types.let_name
            && condition_name = phi_decl.Pia__Mir_types.let_name
            && phi.Pia__Mir_types.phi_target = phi_decl.Pia__Mir_types.let_name
            && phi.Pia__Mir_types.phi_inputs
               = [
                   ("entry", let_decl.Pia__Mir_types.let_name);
                   ("loop", body_decl.Pia__Mir_types.let_name);
                 ]
            && copy_target = phi_decl.Pia__Mir_types.let_name
            && copy_value.Pia__Mir_types.node
               = Pia__Mir_types.Variable body_decl.Pia__Mir_types.let_name
            && use_expression.Pia__Mir_types.node
               = Pia__Mir_types.Variable phi_decl.Pia__Mir_types.let_name
        | _ -> false)
    | _ -> false);
  let nested_match_block =
    Pia__Mir_ssa.ssa_rename_block
      (List.map
         (fun statement ->
           Pia__Mir_convert.of_hir_statement (Hir.lower_statement statement))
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
     Pia__Mir_types.Let let_decl;
     Pia__Mir_types.Let join_decl;
     Pia__Mir_types.Let y_decl;
     Pia__Mir_types.Phi phi;
     Pia__Mir_types.Expr x_use;
     Pia__Mir_types.Expr y_use;
    ] -> (
        match y_decl.Pia__Mir_types.let_value.Pia__Mir_types.node with
        | Pia__Mir_types.Binary (Ast.Add, left, right) -> (
            match right.Pia__Mir_types.node with
            | Pia__Mir_types.Match (_, [ case ]) -> (
                match case.Pia__Mir_types.body with
                | [
                 Pia__Mir_types.Let case_decl;
                 Pia__Mir_types.Let temp_decl;
                 Pia__Mir_types.Assign (copy_target, copy_value, _);
                 Pia__Mir_types.Expr temp_use;
                ] ->
                    join_decl.Pia__Mir_types.let_value.Pia__Mir_types.node
                    = Pia__Mir_types.Variable let_decl.Pia__Mir_types.let_name
                    && left.Pia__Mir_types.node
                       = Pia__Mir_types.Variable
                           let_decl.Pia__Mir_types.let_name
                    && copy_target = join_decl.Pia__Mir_types.let_name
                    && copy_value.Pia__Mir_types.node
                       = Pia__Mir_types.Variable
                           case_decl.Pia__Mir_types.let_name
                    && temp_decl.Pia__Mir_types.let_value.Pia__Mir_types.node
                       = Pia__Mir_types.Literal (Ast.IntLiteral "10")
                    && temp_use.Pia__Mir_types.node
                       = Pia__Mir_types.Variable
                           temp_decl.Pia__Mir_types.let_name
                    && phi.Pia__Mir_types.phi_target
                       = join_decl.Pia__Mir_types.let_name
                    && phi.Pia__Mir_types.phi_inputs
                       = [ ("case1", case_decl.Pia__Mir_types.let_name) ]
                    && x_use.Pia__Mir_types.node
                       = Pia__Mir_types.Variable
                           join_decl.Pia__Mir_types.let_name
                    && y_use.Pia__Mir_types.node
                       = Pia__Mir_types.Variable y_decl.Pia__Mir_types.let_name
                | _ -> false)
            | _ -> false)
        | _ -> false)
    | _ -> false);
  let nested_try_block =
    Pia__Mir_ssa.ssa_rename_block
      (List.map
         (fun statement ->
           Pia__Mir_convert.of_hir_statement (Hir.lower_statement statement))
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
     Pia__Mir_types.Let let_decl;
     Pia__Mir_types.Let join_decl;
     Pia__Mir_types.Return (Some returned, _);
     Pia__Mir_types.Phi phi;
    ] -> (
        match returned.Pia__Mir_types.node with
        | Pia__Mir_types.Binary (_, left, right) -> (
            match right.Pia__Mir_types.node with
            | Pia__Mir_types.Try (try_body, [ case ]) -> (
                match (try_body, case.Pia__Mir_types.body) with
                | ( [
                      Pia__Mir_types.Assign (try_target, _, _);
                      Pia__Mir_types.Let try_temp;
                      Pia__Mir_types.Assign (try_copy_target, try_copy_value, _);
                      Pia__Mir_types.Expr try_temp_use;
                    ],
                    [
                      Pia__Mir_types.Let case_decl;
                      Pia__Mir_types.Let case_temp;
                      Pia__Mir_types.Assign
                        (case_copy_target, case_copy_value, _);
                      Pia__Mir_types.Expr case_temp_use;
                    ] ) ->
                    join_decl.Pia__Mir_types.let_value.Pia__Mir_types.node
                    = Pia__Mir_types.Variable let_decl.Pia__Mir_types.let_name
                    && left.Pia__Mir_types.node
                       = Pia__Mir_types.Variable
                           let_decl.Pia__Mir_types.let_name
                    && try_target = let_decl.Pia__Mir_types.let_name
                    && try_copy_target = join_decl.Pia__Mir_types.let_name
                    && try_copy_value.Pia__Mir_types.node
                       = Pia__Mir_types.Variable
                           let_decl.Pia__Mir_types.let_name
                    && try_temp.Pia__Mir_types.let_value.Pia__Mir_types.node
                       = Pia__Mir_types.Literal (Ast.IntLiteral "20")
                    && try_temp_use.Pia__Mir_types.node
                       = Pia__Mir_types.Variable
                           try_temp.Pia__Mir_types.let_name
                    && case_copy_target = join_decl.Pia__Mir_types.let_name
                    && case_copy_value.Pia__Mir_types.node
                       = Pia__Mir_types.Variable
                           case_decl.Pia__Mir_types.let_name
                    && case_temp_use.Pia__Mir_types.node
                       = Pia__Mir_types.Variable
                           case_temp.Pia__Mir_types.let_name
                    && phi.Pia__Mir_types.phi_target
                       = join_decl.Pia__Mir_types.let_name
                    && phi.Pia__Mir_types.phi_inputs
                       = [
                           ("try", let_decl.Pia__Mir_types.let_name);
                           ("case1", case_decl.Pia__Mir_types.let_name);
                         ]
                | _ -> false)
            | _ -> false)
        | _ -> false)
    | _ -> false);
  let nested_if_block =
    Pia__Mir_ssa.ssa_rename_block
      (List.map
         (fun statement ->
           Pia__Mir_convert.of_hir_statement (Hir.lower_statement statement))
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
     Pia__Mir_types.Let let_decl;
     Pia__Mir_types.Let join_decl;
     Pia__Mir_types.If if_stmt;
     Pia__Mir_types.Phi phi;
     Pia__Mir_types.Expr use_expression;
    ] -> (
        match
          ( if_stmt.Pia__Mir_types.then_body,
            if_stmt.Pia__Mir_types.else_body,
            if_stmt.Pia__Mir_types.condition.Pia__Mir_types.node )
        with
        | ( [ Pia__Mir_types.Expr then_use ],
            Some [ Pia__Mir_types.Expr else_use ],
            Pia__Mir_types.Match (_, [ case ]) ) -> (
            match case.Pia__Mir_types.body with
            | [
             Pia__Mir_types.Let case_decl;
             Pia__Mir_types.Let temp_decl;
             Pia__Mir_types.Assign (copy_target, copy_value, _);
             Pia__Mir_types.Expr temp_use;
            ] ->
                join_decl.Pia__Mir_types.let_value.Pia__Mir_types.node
                = Pia__Mir_types.Variable let_decl.Pia__Mir_types.let_name
                && then_use.Pia__Mir_types.node
                   = Pia__Mir_types.Variable join_decl.Pia__Mir_types.let_name
                && else_use.Pia__Mir_types.node
                   = Pia__Mir_types.Variable join_decl.Pia__Mir_types.let_name
                && copy_target = join_decl.Pia__Mir_types.let_name
                && copy_value.Pia__Mir_types.node
                   = Pia__Mir_types.Variable case_decl.Pia__Mir_types.let_name
                && temp_decl.Pia__Mir_types.let_value.Pia__Mir_types.node
                   = Pia__Mir_types.Literal (Ast.BoolLiteral true)
                && temp_use.Pia__Mir_types.node
                   = Pia__Mir_types.Variable temp_decl.Pia__Mir_types.let_name
                && phi.Pia__Mir_types.phi_target
                   = join_decl.Pia__Mir_types.let_name
                && phi.Pia__Mir_types.phi_inputs
                   = [ ("case1", case_decl.Pia__Mir_types.let_name) ]
                && use_expression.Pia__Mir_types.node
                   = Pia__Mir_types.Variable join_decl.Pia__Mir_types.let_name
            | _ -> false)
        | _ -> false)
    | _ -> false);
  let nested_while_block =
    Pia__Mir_ssa.ssa_rename_block
      (List.map
         (fun statement ->
           Pia__Mir_convert.of_hir_statement (Hir.lower_statement statement))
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
     Pia__Mir_types.Let let_decl;
     Pia__Mir_types.Let join_decl;
     Pia__Mir_types.While (condition, body, _);
     Pia__Mir_types.Phi phi;
     Pia__Mir_types.Expr use_expression;
    ] -> (
        match (condition.Pia__Mir_types.node, body) with
        | Pia__Mir_types.Match (_, [ case ]), [ Pia__Mir_types.Expr body_use ]
          -> (
            match case.Pia__Mir_types.body with
            | [
             Pia__Mir_types.Let incr_decl;
             Pia__Mir_types.Let temp_decl;
             Pia__Mir_types.Assign (copy_target, copy_value, _);
             Pia__Mir_types.Expr temp_use;
            ] ->
                join_decl.Pia__Mir_types.let_value.Pia__Mir_types.node
                = Pia__Mir_types.Variable let_decl.Pia__Mir_types.let_name
                && (match
                      incr_decl.Pia__Mir_types.let_value.Pia__Mir_types.node
                    with
                   | Pia__Mir_types.Binary (_, incr_left, _) ->
                       incr_left.Pia__Mir_types.node
                       = Pia__Mir_types.Variable
                           let_decl.Pia__Mir_types.let_name
                   | _ -> false)
                && (match
                      temp_decl.Pia__Mir_types.let_value.Pia__Mir_types.node
                    with
                   | Pia__Mir_types.Binary (_, temp_left, _) ->
                       temp_left.Pia__Mir_types.node
                       = Pia__Mir_types.Variable
                           incr_decl.Pia__Mir_types.let_name
                   | _ -> false)
                && copy_target = join_decl.Pia__Mir_types.let_name
                && copy_value.Pia__Mir_types.node
                   = Pia__Mir_types.Variable incr_decl.Pia__Mir_types.let_name
                && temp_use.Pia__Mir_types.node
                   = Pia__Mir_types.Variable temp_decl.Pia__Mir_types.let_name
                && phi.Pia__Mir_types.phi_target
                   = join_decl.Pia__Mir_types.let_name
                && phi.Pia__Mir_types.phi_inputs
                   = [ ("case1", incr_decl.Pia__Mir_types.let_name) ]
                && body_use.Pia__Mir_types.node
                   = Pia__Mir_types.Variable join_decl.Pia__Mir_types.let_name
                && use_expression.Pia__Mir_types.node
                   = Pia__Mir_types.Variable join_decl.Pia__Mir_types.let_name
            | _ -> false)
        | _ -> false)
    | _ -> false);
  let conditional_match_block =
    Pia__Mir_ssa.ssa_rename_block
      (List.map
         (fun statement ->
           Pia__Mir_convert.of_hir_statement (Hir.lower_statement statement))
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
     Pia__Mir_types.Let let_decl;
     Pia__Mir_types.Let join_decl;
     Pia__Mir_types.Let y_decl;
     Pia__Mir_types.Phi phi;
     Pia__Mir_types.Expr use_expression;
    ] -> (
        match y_decl.Pia__Mir_types.let_value.Pia__Mir_types.node with
        | Pia__Mir_types.Binary (_, conditional, right) -> (
            match conditional.Pia__Mir_types.node with
            | Pia__Mir_types.Match (_, [ then_case; else_case ]) -> (
                match
                  (then_case.Pia__Mir_types.body, else_case.Pia__Mir_types.body)
                with
                | ( [
                      Pia__Mir_types.Let nested_join;
                      Pia__Mir_types.Phi nested_phi;
                      Pia__Mir_types.Let _then_temp;
                      Pia__Mir_types.Assign
                        (then_copy_target, then_copy_value, _);
                      Pia__Mir_types.Expr _then_use;
                    ],
                    [
                      Pia__Mir_types.Let _else_temp;
                      Pia__Mir_types.Assign
                        (else_copy_target, else_copy_value, _);
                      Pia__Mir_types.Expr _else_use;
                    ] ) ->
                    then_case.Pia__Mir_types.pattern
                    = Ast.LiteralPattern (Ast.BoolLiteral true)
                    && else_case.Pia__Mir_types.pattern
                       = Ast.LiteralPattern (Ast.BoolLiteral false)
                    && join_decl.Pia__Mir_types.let_value.Pia__Mir_types.node
                       = Pia__Mir_types.Variable
                           let_decl.Pia__Mir_types.let_name
                    && right.Pia__Mir_types.node
                       = Pia__Mir_types.Variable
                           join_decl.Pia__Mir_types.let_name
                    && then_copy_target = join_decl.Pia__Mir_types.let_name
                    && then_copy_value.Pia__Mir_types.node
                       = Pia__Mir_types.Variable
                           nested_join.Pia__Mir_types.let_name
                    && nested_phi.Pia__Mir_types.phi_target
                       = nested_join.Pia__Mir_types.let_name
                    && else_copy_target = join_decl.Pia__Mir_types.let_name
                    && else_copy_value.Pia__Mir_types.node
                       = Pia__Mir_types.Variable
                           let_decl.Pia__Mir_types.let_name
                    && phi.Pia__Mir_types.phi_target
                       = join_decl.Pia__Mir_types.let_name
                    && phi.Pia__Mir_types.phi_inputs
                       = [
                           ("then", nested_join.Pia__Mir_types.let_name);
                           ("else", let_decl.Pia__Mir_types.let_name);
                         ]
                    && use_expression.Pia__Mir_types.node
                       = Pia__Mir_types.Variable
                           join_decl.Pia__Mir_types.let_name
                | _ -> false)
            | _ -> false)
        | _ -> false)
    | _ -> false);
  let conditional_try_block =
    Pia__Mir_ssa.ssa_rename_block
      (List.map
         (fun statement ->
           Pia__Mir_convert.of_hir_statement (Hir.lower_statement statement))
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
     Pia__Mir_types.Let let_decl;
     Pia__Mir_types.Let join_decl;
     Pia__Mir_types.Let y_decl;
     Pia__Mir_types.Phi phi;
     Pia__Mir_types.Expr use_expression;
    ] -> (
        match y_decl.Pia__Mir_types.let_value.Pia__Mir_types.node with
        | Pia__Mir_types.Match (_, [ then_case; else_case ]) -> (
            match
              (then_case.Pia__Mir_types.body, else_case.Pia__Mir_types.body)
            with
            | ( [
                  Pia__Mir_types.Let _then_temp;
                  Pia__Mir_types.Assign (then_copy_target, then_copy_value, _);
                  Pia__Mir_types.Expr _then_use;
                ],
                [
                  Pia__Mir_types.Let try_join;
                  Pia__Mir_types.Phi _try_phi;
                  Pia__Mir_types.Let else_temp;
                  Pia__Mir_types.Assign (else_copy_target, else_copy_value, _);
                  Pia__Mir_types.Expr _else_use;
                ] ) ->
                then_copy_target = join_decl.Pia__Mir_types.let_name
                && then_copy_value.Pia__Mir_types.node
                   = Pia__Mir_types.Variable let_decl.Pia__Mir_types.let_name
                && (match
                      else_temp.Pia__Mir_types.let_value.Pia__Mir_types.node
                    with
                   | Pia__Mir_types.Try _ -> true
                   | _ -> false)
                && else_copy_target = join_decl.Pia__Mir_types.let_name
                && else_copy_value.Pia__Mir_types.node
                   = Pia__Mir_types.Variable try_join.Pia__Mir_types.let_name
                && phi.Pia__Mir_types.phi_target
                   = join_decl.Pia__Mir_types.let_name
                && phi.Pia__Mir_types.phi_inputs
                   = [
                       ("then", let_decl.Pia__Mir_types.let_name);
                       ("else", try_join.Pia__Mir_types.let_name);
                     ]
                && use_expression.Pia__Mir_types.node
                   = Pia__Mir_types.Variable join_decl.Pia__Mir_types.let_name
            | _ -> false)
        | _ -> false)
    | _ -> false);
  let conditional_plain_block =
    Pia__Mir_ssa.ssa_rename_block
      (List.map
         (fun statement ->
           Pia__Mir_convert.of_hir_statement (Hir.lower_statement statement))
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
    | [ Pia__Mir_types.Let let_decl; Pia__Mir_types.Let y_decl ] -> (
        match y_decl.Pia__Mir_types.let_value.Pia__Mir_types.node with
        | Pia__Mir_types.Conditional (_, then_value, else_value) -> (
            match
              (then_value.Pia__Mir_types.node, else_value.Pia__Mir_types.node)
            with
            | ( Pia__Mir_types.Binary (_, then_left, _),
                Pia__Mir_types.Binary (_, else_left, _) ) ->
                then_left.Pia__Mir_types.node
                = Pia__Mir_types.Variable let_decl.Pia__Mir_types.let_name
                && else_left.Pia__Mir_types.node
                   = Pia__Mir_types.Variable let_decl.Pia__Mir_types.let_name
            | _ -> false)
        | _ -> false)
    | _ -> false);
  let guard_match_block =
    Pia__Mir_ssa.ssa_rename_block
      (List.map
         (fun statement ->
           Pia__Mir_convert.of_hir_statement (Hir.lower_statement statement))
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
     Pia__Mir_types.Let let_decl;
     Pia__Mir_types.Let join_decl;
     Pia__Mir_types.Expr match_expression;
     Pia__Mir_types.Phi phi;
     Pia__Mir_types.Expr use_expression;
    ] -> (
        match match_expression.Pia__Mir_types.node with
        | Pia__Mir_types.Match (_, [ case ]) -> (
            match (case.Pia__Mir_types.guard, case.Pia__Mir_types.body) with
            | ( Some guard,
                [
                  Pia__Mir_types.Let _temp;
                  Pia__Mir_types.Assign (copy_target, copy_value, _);
                  Pia__Mir_types.Expr _temp_use;
                ] ) -> (
                match guard.Pia__Mir_types.node with
                | Pia__Mir_types.Try (guard_body, []) -> (
                    match guard_body with
                    | [
                     Pia__Mir_types.Let guard_join;
                     Pia__Mir_types.Phi nested_phi;
                     Pia__Mir_types.Expr _guard_expr;
                    ] ->
                        guard_join.Pia__Mir_types.let_value.Pia__Mir_types.node
                        = Pia__Mir_types.Variable
                            let_decl.Pia__Mir_types.let_name
                        && nested_phi.Pia__Mir_types.phi_target
                           = guard_join.Pia__Mir_types.let_name
                        && copy_target = join_decl.Pia__Mir_types.let_name
                        && copy_value.Pia__Mir_types.node
                           = Pia__Mir_types.Variable
                               guard_join.Pia__Mir_types.let_name
                        && phi.Pia__Mir_types.phi_target
                           = join_decl.Pia__Mir_types.let_name
                        && phi.Pia__Mir_types.phi_inputs
                           = [ ("case1", guard_join.Pia__Mir_types.let_name) ]
                        && use_expression.Pia__Mir_types.node
                           = Pia__Mir_types.Variable
                               join_decl.Pia__Mir_types.let_name
                    | _ -> false)
                | _ -> false)
            | _ -> false)
        | _ -> false)
    | _ -> false);
  let guard_fallthrough_block =
    Pia__Mir_ssa.ssa_rename_block
      (List.map
         (fun statement ->
           Pia__Mir_convert.of_hir_statement (Hir.lower_statement statement))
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
     Pia__Mir_types.Let let_decl;
     Pia__Mir_types.Let join_decl;
     Pia__Mir_types.Expr match_expression;
     Pia__Mir_types.Phi phi;
     Pia__Mir_types.Expr use_expression;
    ] -> (
        match match_expression.Pia__Mir_types.node with
        | Pia__Mir_types.Match (_, [ first_case; second_case ]) -> (
            match
              (first_case.Pia__Mir_types.guard, second_case.Pia__Mir_types.body)
            with
            | ( Some guard,
                [
                  Pia__Mir_types.Let _temp;
                  Pia__Mir_types.Assign (copy_target, copy_value, _);
                  Pia__Mir_types.Expr _temp_use;
                ] ) -> (
                match guard.Pia__Mir_types.node with
                | Pia__Mir_types.Try (guard_body, []) -> (
                    match guard_body with
                    | [
                     Pia__Mir_types.Let guard_join;
                     Pia__Mir_types.Phi _nested_phi;
                     Pia__Mir_types.Expr _guard_expr;
                    ] ->
                        guard_join.Pia__Mir_types.let_value.Pia__Mir_types.node
                        = Pia__Mir_types.Variable
                            let_decl.Pia__Mir_types.let_name
                        && copy_target = join_decl.Pia__Mir_types.let_name
                        && copy_value.Pia__Mir_types.node
                           = Pia__Mir_types.Variable
                               guard_join.Pia__Mir_types.let_name
                        && phi.Pia__Mir_types.phi_target
                           = join_decl.Pia__Mir_types.let_name
                        && phi.Pia__Mir_types.phi_inputs
                           = [
                               ("case1", guard_join.Pia__Mir_types.let_name);
                               ("case2", guard_join.Pia__Mir_types.let_name);
                             ]
                        && use_expression.Pia__Mir_types.node
                           = Pia__Mir_types.Variable
                               join_decl.Pia__Mir_types.let_name
                    | _ -> false)
                | _ -> false)
            | _ -> false)
        | _ -> false)
    | _ -> false);
  let default_closure_block =
    Pia__Mir_ssa.ssa_rename_block
      (List.map
         (fun statement ->
           Pia__Mir_convert.of_hir_statement (Hir.lower_statement statement))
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
                  Ast.closure_type_params = [];
                  Ast.closure_type_param_constraints = [];
                  Ast.closure_type_param_constraint_args = [];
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
                  closure_mutable_params = [];
                  closure_return = Some Ast.Int;
                  closure_body = [ Ast.Return (Some (Ast.Variable "p"), None) ];
                  closure_captures = [];
                });
         ])
  in
  check "MIR SSA closure default nested match materializes join"
    (match default_closure_block with
    | [ Pia__Mir_types.Let let_decl; Pia__Mir_types.Expr closure_expression ]
      -> (
        match closure_expression.Pia__Mir_types.node with
        | Pia__Mir_types.Closure closure -> (
            match closure.Pia__Mir_types.closure_params with
            | [ (_, _, Some default) ] -> (
                match default.Pia__Mir_types.node with
                | Pia__Mir_types.Try (default_body, []) -> (
                    match default_body with
                    | [
                     Pia__Mir_types.Let join_decl;
                     Pia__Mir_types.Phi _phi;
                     Pia__Mir_types.Expr default_expr;
                    ] -> (
                        match default_expr.Pia__Mir_types.node with
                        | Pia__Mir_types.Binary (_, _, right) ->
                            join_decl.Pia__Mir_types.let_value
                              .Pia__Mir_types.node
                            = Pia__Mir_types.Variable
                                let_decl.Pia__Mir_types.let_name
                            && right.Pia__Mir_types.node
                               = Pia__Mir_types.Variable
                                   join_decl.Pia__Mir_types.let_name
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
    (List.map Pia__Mir_convert.to_hir_mir_statement
       (Pia__Mir_mono.lower_block block)
    = block);
  check "MIR matching conversion"
    (Pia__Mir_convert.to_hir_mir_case
       (Pia__Mir_mono.lower_case (Hir.lower_case match_case))
    = Hir.lower_case match_case);
  check "MIR closure conversion"
    (Pia__Mir_convert.to_hir_mir_closure_decl
       (Pia__Mir_mono.lower_closure (Hir.lower_closure closure))
    = Hir.lower_closure closure)
