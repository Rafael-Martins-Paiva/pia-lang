module Ast = Pia__Ast
module Check_types = Pia__Check_types
module Hir = Pia__Hir

let check name condition =
  if condition then print_endline ("ok - " ^ name)
  else (
    prerr_endline ("FAIL - " ^ name);
    exit 1)

let () =
  let expression =
    Ast.Conditional
      ( Ast.Binary (Ast.Less, Ast.Variable "x", Ast.Literal (Ast.IntLiteral "1")),
        Ast.Call
          ( Ast.Variable "f",
            [ { name = Some "value"; value = Ast.Variable "x" } ] ),
        Ast.Match
          ( Ast.Variable "x",
            [
              {
                pattern = Ast.VariablePattern "value";
                guard = None;
                body = [ Ast.Expr (Ast.Variable "value") ];
                span = None;
              };
            ] ) )
  in
  check "HIR expression roundtrip preserves checked AST"
    (Hir.roundtrip expression = expression);
  check "HIR preserves recursive lists + tuples"
    (Hir.roundtrip
       (Ast.List [ Ast.Tuple [ Ast.Variable "x"; Ast.Variable "y" ] ])
    = Ast.List [ Ast.Tuple [ Ast.Variable "x"; Ast.Variable "y" ] ]);
  check "HIR preserves FString"
    (Hir.roundtrip
       (Ast.FString [ Ast.FLiteral "x"; Ast.FExpression (Ast.Variable "x") ])
    = Ast.FString [ Ast.FLiteral "x"; Ast.FExpression (Ast.Variable "x") ]);
  let match_case : Ast.case =
    {
      pattern = Ast.ConstructorPattern ("Some", [ Ast.VariablePattern "value" ]);
      guard =
        Some
          (Ast.Binary
             ( Ast.Greater,
               Ast.Variable "value",
               Ast.Literal (Ast.IntLiteral "0") ));
      body = [ Ast.Expr (Ast.Variable "value") ];
      span = None;
    }
  in
  let let_decl : Ast.let_decl =
    {
      let_name = "x";
      let_type = Some Ast.Int;
      let_value = Ast.Literal (Ast.IntLiteral "1");
      let_mutable = false;
      let_recursive = false;
      let_span = None;
    }
  in
  let closure : Ast.closure_decl =
    {
      Ast.closure_type_params = [];
      Ast.closure_type_param_constraints = [];
      Ast.closure_type_param_constraint_args = [];
      closure_params =
        [ ("x", Ast.Int, Some (Ast.Literal (Ast.IntLiteral "1"))) ];
      closure_mutable_params = [];
      closure_return = Some Ast.Int;
      closure_body =
        [ Ast.Let let_decl; Ast.Return (Some (Ast.Variable "x"), None) ];
      closure_captures = [];
    }
  in
  let block : Ast.statement list =
    [
      Ast.Let let_decl;
      Ast.Expr (Ast.Match (Ast.Variable "x", [ match_case ]));
      Ast.Expr (Ast.Closure closure);
      Ast.If
        {
          condition = Ast.Variable "x";
          then_body = [ Ast.Expr (Ast.Variable "x") ];
          elifs = [];
          else_body = Some [];
          if_span = None;
        };
      Ast.While (Ast.Variable "x", [ Ast.Expr (Ast.Variable "x") ], None);
      Ast.For
        ( "item",
          Ast.List [ Ast.Variable "x" ],
          [ Ast.Expr (Ast.Variable "item") ],
          None );
      Ast.FieldAssign ("record", "field", Ast.Variable "x", None);
      Ast.NestedFieldAssign
        ("record", [ "field"; "nested" ], Ast.Variable "x", None);
      Ast.IndexAssign
        ("record", Ast.Literal (Ast.IntLiteral "0"), Ast.Variable "x", None);
      Ast.With ([], [ Ast.Expr (Ast.Variable "x") ], None);
      Ast.Errdefer [ Ast.Expr (Ast.Variable "x") ];
      Ast.Expr
        (Ast.TryFinally
           ( [ Ast.Expr (Ast.Variable "x") ],
             [ match_case ],
             [ Ast.Expr (Ast.Variable "x") ] ));
      Ast.Expr (Ast.Try ([ Ast.Expr (Ast.Variable "x") ], [ match_case ]));
      Ast.Expr (Ast.Raise (Ast.Variable "x"));
      Ast.Return (Some (Ast.Variable "x"), None);
    ]
  in
  check "HIR match + case roundtrip"
    (Hir.roundtrip (Ast.Match (Ast.Variable "x", [ match_case ]))
    = Ast.Match (Ast.Variable "x", [ match_case ]));
  check "HIR let roundtrip"
    (Hir.roundtrip_statement (Ast.Let let_decl) = Ast.Let let_decl);
  check "HIR closure roundtrip"
    (Hir.roundtrip (Ast.Closure closure) = Ast.Closure closure);
  check "HIR full block roundtrip" (Hir.roundtrip_block block = block);
  check "HIR checked case conversion"
    (Hir.to_ast_case (Hir.lower_case match_case) = match_case);
  check "HIR checked closure conversion"
    (Hir.to_ast_closure (Hir.lower_closure closure) = closure);
  let lowered = Hir.lower_with_type Check_types.TInt (Ast.Variable "x") in
  check "HIR type annotation" (Hir.type_of lowered = Some Check_types.TInt);
  check "HIR default type annotation"
    (Hir.type_of (Hir.lower (Ast.Variable "x")) = None)
