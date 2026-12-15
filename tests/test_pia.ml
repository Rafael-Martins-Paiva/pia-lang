module Diagnostic = Pia.Diagnostic
module Pipeline = Pia.Pipeline
module Reserved = Pia.Reserved
module Result_ext = Pia.Result_ext
module Source_file = Pia.Source_file
module Span = Pia.Span

let failures = ref []

let check name condition =
  if condition then Printf.printf "ok - %s\n" name
  else (
    failures := name :: !failures;
    Printf.eprintf "not ok - %s\n" name)

let check_string name expected actual =
  check name (String.equal expected actual);
  if not (String.equal expected actual) then
    Printf.eprintf "  expected: %s\n  actual:   %s\n" expected actual

let string_contains haystack needle =
  let needle_length = String.length needle in
  let rec contains index =
    if index + needle_length > String.length haystack then false
    else if String.sub haystack index needle_length = needle then true
    else contains (index + 1)
  in
  if needle_length = 0 then true else contains 0

let diagnostic name = Diagnostic.error ~code:"E_TEST" ~message:name ()

let test_span () =
  let contents = "abc\nde" in
  let first = Span.pos_of_offset contents 0 in
  let second_line = Span.pos_of_offset contents 4 in
  check "span starts at line one column one"
    (first.line = 1 && first.column = 1 && first.offset = 0);
  check "span tracks newlines"
    (second_line.line = 2 && second_line.column = 1 && second_line.offset = 4);
  let span =
    Span.of_offsets ~file:"test.pia" ~contents ~start_offset:4 ~end_offset:5
  in
  check_string "span location" "test.pia:2:1" (Span.format_location span)

let test_source_file () =
  let source = Source_file.make ~name:"test.pia" ~contents:"abc\nde" in
  let span = Source_file.span source ~start_offset:4 ~end_offset:5 in
  check "source file preserves name" (String.equal span.file "test.pia");
  check "source file maps offsets" (span.start_pos.line = 2)

let test_diagnostic () =
  let rendered =
    Diagnostic.error ~code:"E_EXPOSE_UNKNOWN"
      ~message:"name in #[expose] does not exist"
      ~span:(Span.empty ~file:"test.pia")
      ~notes:[ "name checked in this module" ]
      ~hints:[ "remove it from #[expose]" ]
      ()
    |> Diagnostic.render
  in
  check "diagnostic includes location" (string_contains rendered "test.pia:1:1");
  check "diagnostic includes code" (string_contains rendered "E_EXPOSE_UNKNOWN");
  check "diagnostic includes hint"
    (string_contains rendered "remove it from #[expose]")

let test_diagnostic_json () =
  let span =
    Span.make ~file:"test.pia"
      ~start_pos:{ Span.offset = 1; line = 1; column = 2 }
      ~end_pos:{ Span.offset = 4; line = 1; column = 5 }
  in
  let rendered =
    Diagnostic.error ~code:"E_TEST"
      ~message:"quote=\" newline=\n slash=\\ control=\001" ~span
      ~notes:[ "note" ] ~hints:[ "hint" ] ()
    |> fun diagnostic -> Diagnostic.render_json [ diagnostic ]
  in
  check "diagnostic JSON severity + code"
    (string_contains rendered "\"severity\":\"error\""
    && string_contains rendered "\"code\":\"E_TEST\"");
  check "diagnostic JSON escaping"
    (string_contains rendered "quote=\\\""
    && string_contains rendered "newline=\\n"
    && string_contains rendered "slash=\\\\"
    && string_contains rendered "control=\\u0001");
  check "diagnostic JSON span"
    (string_contains rendered "\"file\":\"test.pia\""
    && string_contains rendered "\"line\":1"
    && string_contains rendered "\"column\":2"
    && string_contains rendered "\"offset\":4");
  check "diagnostic JSON notes + hints"
    (string_contains rendered "\"notes\":[\"note\"]"
    && string_contains rendered "\"hints\":[\"hint\"]");
  check_string "diagnostic JSON empty" "[]" (Diagnostic.render_json [])

let test_pipeline () =
  let increment = Pipeline.named "increment" (fun value -> Ok (value + 1)) in
  let double = Pipeline.named "double" (fun value -> Ok (value * 2)) in
  check "pipeline runs passes in order"
    (Pipeline.run [ increment; double ] 1 = Ok 4);
  let stop = Pipeline.named "stop" (fun _ -> Error [ diagnostic "stop" ]) in
  match Pipeline.run [ stop; increment ] 1 with
  | Error [ reported ] ->
      check "pipeline short circuits" (reported.code = "E_TEST")
  | _ -> check "pipeline short circuits" false

let test_check_types () =
  let module Types = Pia__Check_types in
  check_string "check types render nested signatures"
    "(int, list[bool]) -> result[str, int]"
    (Types.type_name
       (Types.TFun
          ( [ Types.TInt; Types.TList Types.TBool ],
            Types.TResult (Types.TStr, Types.TInt) )));
  let left_result = Types.fresh_var () in
  let left_item = Types.fresh_var () in
  let right_result = Types.fresh_var () in
  let right_item = Types.fresh_var () in
  Types.unify left_item Types.TInt;
  Types.unify left_result (Types.TList left_item);
  Types.unify right_item Types.TStr;
  Types.unify right_result (Types.TOption right_item);
  check_string "independent inference stays isolated" "list[int]"
    (Types.type_name (Types.prune left_result));
  check_string "interleaved inference keeps types separate" "option[str]"
    (Types.type_name (Types.prune right_result));
  let recursive = Types.fresh_var () in
  let rejected =
    try
      Types.unify recursive (Types.TList recursive);
      false
    with Pia__Check_error.Check_error _ -> true
  in
  check "occurs check rejects recursive types" rejected;
  check_string "rejected unification leaves type unresolved" "unknown"
    (Types.type_name recursive)

let test_typed_hir_propagation () =
  let module Hir = Pia__Hir in
  let module Mir = Pia__Mir in
  let source =
    {pia|exception Boom

def probe(value: int) -> int:
    let f = fn(amount: int) -> int:
        return value + amount
    return try:
        match value:
            case 0:
                f(1)
            case _:
                raise Boom
    case Boom:
        f(2)
    finally:
        print("cleanup")

def main() -> unit:
    print(probe(0))
|pia}
  in
  let type_name_of = function
    | Some ty -> Pia__Check_types.type_name (Pia__Check_types.prune ty)
    | None -> "<none>"
  in
  let checked =
    try
      Some
        (Pia__Pia_driver.check_source ~source_name:"test.pia" ~contents:source
           ~options:
             {
               Pia__Pia_driver.release = false;
               unseal = [];
               legacy_visibility = false;
               no_expose_all = false;
             })
    with Pia__Check_error.Check_error _ -> None
  in
  match checked with
  | None -> check "typed HIR propagation source checks" false
  | Some checked_result -> (
      let functions =
        List.concat_map
          (fun (module_ : Pia__Check_driver.checked_module) ->
            module_.Pia__Check_driver.checked_functions)
          checked_result.Pia__Check_driver.modules
      in
      let probe =
        List.find_opt
          (fun (func : Pia__Check_driver.checked_function) ->
            String.ends_with ~suffix:"probe"
              func.Pia__Check_driver.checked_function_info
                .Pia__Check.func_qualified_name)
          functions
      in
      match probe with
      | None -> check "typed HIR propagation finds probe function" false
      | Some probe_function -> (
          let ast_body =
            probe_function.Pia__Check_driver.checked_function_body
          in
          let hir_body = List.map Hir.lower_statement ast_body in
          let mir_body = Mir.lower_block hir_body in
          let hir_closure_type =
            match hir_body with
            | Hir.Let let_decl :: _ ->
                type_name_of let_decl.Hir.let_value.Hir.type_
            | _ -> "<missing>"
          in
          check_string "typed HIR closure expression type"
            "(amount: int) -> int" hir_closure_type;
          let hir_closure_return_type =
            match hir_body with
            | Hir.Let let_decl :: _ -> (
                match let_decl.Hir.let_value.Hir.node with
                | Hir.Closure closure -> (
                    match closure.Hir.closure_body with
                    | [ Hir.Return (Some expression, _) ] ->
                        type_name_of expression.Hir.type_
                    | _ -> "<missing>")
                | _ -> "<missing>")
            | _ -> "<missing>"
          in
          check_string "typed HIR closure return expression type" "int"
            hir_closure_return_type;
          let hir_try =
            match hir_body with
            | _ :: Hir.Return (Some expression, _) :: _ -> Some expression
            | _ -> None
          in
          check_string "typed HIR try/finally expression type" "int"
            (match hir_try with
            | Some expression -> type_name_of expression.Hir.type_
            | None -> "<missing>");
          let hir_match_scrutinee_type =
            match hir_try with
            | Some try_expression -> (
                match try_expression.Hir.node with
                | Hir.TryFinally (try_body, _, _) -> (
                    match try_body with
                    | [ Hir.Expr match_expression ] -> (
                        match match_expression.Hir.node with
                        | Hir.Match (scrutinee, _) ->
                            type_name_of scrutinee.Hir.type_
                        | _ -> "<missing>")
                    | _ -> "<missing>")
                | _ -> "<missing>")
            | None -> "<missing>"
          in
          check_string "typed HIR match scrutinee type" "int"
            hir_match_scrutinee_type;
          let hir_raise_type =
            match hir_try with
            | Some try_expression -> (
                match try_expression.Hir.node with
                | Hir.TryFinally (try_body, _, _) -> (
                    match try_body with
                    | [ Hir.Expr match_expression ] -> (
                        match match_expression.Hir.node with
                        | Hir.Match (_, cases) -> (
                            let raise_case =
                              List.find_opt
                                (fun (case : Hir.case) ->
                                  match case.Hir.body with
                                  | [ Hir.Expr raise_expression ] -> (
                                      match raise_expression.Hir.node with
                                      | Hir.Raise _ -> true
                                      | _ -> false)
                                  | _ -> false)
                                cases
                            in
                            match raise_case with
                            | Some case -> (
                                match case.Hir.body with
                                | [ Hir.Expr raise_expression ] ->
                                    type_name_of raise_expression.Hir.type_
                                | _ -> "<missing>")
                            | None -> "<missing>")
                        | _ -> "<missing>")
                    | _ -> "<missing>")
                | _ -> "<missing>")
            | None -> "<missing>"
          in
          check_string "typed HIR raise expression type" "int" hir_raise_type;
          let mir_closure_type =
            match mir_body with
            | Mir.Let let_decl :: _ ->
                type_name_of let_decl.Mir.let_value.Mir.type_
            | _ -> "<missing>"
          in
          check_string "typed MIR closure expression type"
            "(amount: int) -> int" mir_closure_type;
          let mir_match_scrutinee_type =
            match mir_body with
            | _ :: Mir.Return (Some try_expression, _) :: _ -> (
                match try_expression.Mir.node with
                | Mir.TryFinally (try_body, _, _) -> (
                    match try_body with
                    | [ Mir.Expr match_expression ] -> (
                        match match_expression.Mir.node with
                        | Mir.Match (scrutinee, _) ->
                            type_name_of scrutinee.Mir.type_
                        | _ -> "<missing>")
                    | _ -> "<missing>")
                | _ -> "<missing>")
            | _ -> "<missing>"
          in
          check_string "typed MIR match scrutinee type" "int"
            mir_match_scrutinee_type;
          let generic_checked =
            try
              Some
                (Pia__Pia_driver.check_source ~source_name:"test.pia"
                   ~contents:
                     {pia|
def identity[T](value: T) -> T:
    return value

def main() -> unit:
    print(identity(1))
    print(identity("x"))
|pia}
                   ~options:
                     {
                       Pia__Pia_driver.release = false;
                       unseal = [];
                       legacy_visibility = false;
                       no_expose_all = false;
                     })
            with Pia__Check_error.Check_error _ -> None
          in
          match generic_checked with
          | None -> check "generic monomorphization keys source checks" false
          | Some generic_result -> (
              let generic_functions =
                List.concat_map
                  (fun (module_ : Pia__Check_driver.checked_module) ->
                    module_.Pia__Check_driver.checked_functions)
                  generic_result.Pia__Check_driver.modules
              in
              let generic_main =
                List.find_opt
                  (fun (func : Pia__Check_driver.checked_function) ->
                    String.ends_with ~suffix:"main"
                      func.Pia__Check_driver.checked_function_info
                        .Pia__Check.func_qualified_name)
                  generic_functions
              in
              match generic_main with
              | None -> check "generic monomorphization keys finds main" false
              | Some generic_function -> (
                  let generic_mir_body =
                    Mir.lower_block
                      (List.map Hir.lower_statement
                         generic_function
                           .Pia__Check_driver.checked_function_body)
                  in
                  check_string
                    "generic monomorphization keys from typed MIR calls"
                    "test::identity(int)|test::identity(str)"
                    (String.concat "|"
                       (Mir.monomorphization_keys generic_mir_body));
                  check "generic MIR erasure empties monomorphization keys"
                    (Mir.monomorphization_keys
                       (Mir.erase_block_types generic_mir_body)
                    = []);
                  let clone_directory =
                    Filename.concat
                      (Filename.get_temp_dir_name ())
                      "pia-mono-clone-tests"
                  in
                  if not (Sys.file_exists clone_directory) then
                    Sys.mkdir clone_directory 0o700;
                  let clone_source_path =
                    Filename.concat clone_directory "main.pia"
                  in
                  let clone_source =
                    "def identity[T](value: T) -> T:\n\
                    \    return value\n\n\
                     def main() -> unit:\n\
                    \    print(identity(1))\n\
                    \    print(identity(\"x\"))\n"
                  in
                  let clone_channel = open_out_bin clone_source_path in
                  Fun.protect
                    ~finally:(fun () -> close_out_noerr clone_channel)
                    (fun () -> output_string clone_channel clone_source);
                  match
                    Pia.build_source ~source_name:clone_source_path
                      ~contents:clone_source ~options:Pia.Driver.default_options
                      ()
                  with
                  | Error diagnostics ->
                      check "generic monomorphization clones build" false;
                      prerr_endline (Diagnostic.render_all diagnostics)
                  | Ok artifact ->
                      let clone_generated_c =
                        let channel = open_in_bin (artifact ^ ".c") in
                        Fun.protect
                          ~finally:(fun () -> close_in_noerr channel)
                          (fun () ->
                            really_input_string channel
                              (in_channel_length channel))
                      in
                      let clone_output_path = artifact ^ ".test.log" in
                      let clone_status =
                        Sys.command
                          (Filename.quote artifact ^ " > "
                          ^ Filename.quote clone_output_path)
                      in
                      let clone_output =
                        let channel = open_in_bin clone_output_path in
                        Fun.protect
                          ~finally:(fun () -> close_in_noerr channel)
                          (fun () ->
                            really_input_string channel
                              (in_channel_length channel))
                      in
                      check
                        "generic monomorphization clones emitted per \
                         instantiation"
                        (string_contains clone_generated_c
                           "pia_fn_main__identity__mono_int(PValue \
                            pia_var_value_arg)"
                        && string_contains clone_generated_c
                             "pia_fn_main__identity__mono_str(PValue \
                              pia_var_value_arg)"
                        && string_contains clone_generated_c
                             "pia_fn_main__identity__mono_int(pia_t");
                      check
                        "generic monomorphization original erased function \
                         preserved"
                        (string_contains clone_generated_c
                           "pia_fn_main__identity(PValue pia_var_value_arg)");
                      check_string "generic monomorphization clones output"
                        "1\nx\n" clone_output;
                      check "generic monomorphization clones run"
                        (clone_status = 0)))))

let test_synthetic_type_coverage () =
  let module Ast = Pia__Ast in
  let rec count_missing_expression (expression : Ast.expression) =
    let kind =
      match expression with
      | Ast.Literal _ -> "Literal"
      | Ast.Variable name -> "Variable:" ^ name
      | Ast.Constructor name -> "Constructor:" ^ name
      | Ast.ConstructorValue _ -> "ConstructorValue"
      | Ast.List _ -> "List"
      | Ast.Tuple _ -> "Tuple"
      | Ast.Call _ -> "Call"
      | Ast.CallIndirect _ -> "CallIndirect"
      | Ast.Closure _ -> "Closure"
      | Ast.Field _ -> "Field"
      | Ast.Binary _ -> "Binary"
      | Ast.Unary _ -> "Unary"
      | Ast.Conditional _ -> "Conditional"
      | Ast.Match _ -> "Match"
      | Ast.Raise _ -> "Raise"
      | Ast.Try _ -> "Try"
      | Ast.TryFinally _ -> "TryFinally"
      | Ast.FString _ -> "FString"
      | Ast.Index _ -> "Index"
    in
    let self =
      if Pia__Check_types.expression_type expression = None then [ kind ]
      else []
    in
    let children =
      match expression with
      | Ast.Literal _ | Ast.Variable _ | Ast.Constructor _
      | Ast.ConstructorValue _ ->
          []
      | Ast.List items | Ast.Tuple items ->
          List.fold_left
            (fun total item -> total @ count_missing_expression item)
            [] items
      | Ast.Call (callee, arguments) | Ast.CallIndirect (callee, arguments) ->
          count_missing_expression callee
          @ List.fold_left
              (fun total (argument : Ast.argument) ->
                total @ count_missing_expression argument.value)
              [] arguments
      | Ast.Closure closure ->
          List.fold_left
            (fun total (_, _, default) ->
              total
              @
              match default with
              | None -> []
              | Some default -> count_missing_expression default)
            [] closure.closure_params
          @ count_missing_block closure.closure_body
      | Ast.Field (record, _) -> count_missing_expression record
      | Ast.Binary (_, left, right) ->
          count_missing_expression left @ count_missing_expression right
      | Ast.Unary (_, operand) -> count_missing_expression operand
      | Ast.Conditional (condition, then_value, else_value) ->
          count_missing_expression condition
          @ count_missing_expression then_value
          @ count_missing_expression else_value
      | Ast.Match (scrutinee, cases) ->
          count_missing_expression scrutinee
          @ List.fold_left
              (fun total case -> total @ count_missing_case case)
              [] cases
      | Ast.Raise value -> count_missing_expression value
      | Ast.Try (body, cases) ->
          count_missing_block body
          @ List.fold_left
              (fun total case -> total @ count_missing_case case)
              [] cases
      | Ast.TryFinally (body, cases, finalizer) ->
          count_missing_block body
          @ List.fold_left
              (fun total case -> total @ count_missing_case case)
              [] cases
          @ count_missing_block finalizer
      | Ast.FString parts ->
          List.fold_left
            (fun total part ->
              total
              @
              match part with
              | Ast.FLiteral _ -> []
              | Ast.FExpression expression ->
                  count_missing_expression expression)
            [] parts
      | Ast.Index (collection, index) ->
          count_missing_expression collection @ count_missing_expression index
    in
    self @ children
  and count_missing_case (case : Ast.case) =
    (match case.guard with
    | None -> []
    | Some guard -> count_missing_expression guard)
    @ count_missing_block case.body
  and count_missing_statement (statement : Ast.statement) =
    match statement with
    | Ast.Expr expression -> count_missing_expression expression
    | Ast.Let let_decl -> count_missing_expression let_decl.let_value
    | Ast.Assign (_, value, _)
    | Ast.FieldAssign (_, _, value, _)
    | Ast.NestedFieldAssign (_, _, value, _) ->
        count_missing_expression value
    | Ast.IndexAssign (_, index, value, _) ->
        count_missing_expression index @ count_missing_expression value
    | Ast.Return (value, _) -> (
        match value with
        | None -> []
        | Some value -> count_missing_expression value)
    | Ast.If if_stmt -> (
        count_missing_expression if_stmt.condition
        @ count_missing_block if_stmt.then_body
        @ List.fold_left
            (fun total (condition, body) ->
              total
              @ count_missing_expression condition
              @ count_missing_block body)
            [] if_stmt.elifs
        @
        match if_stmt.else_body with
        | None -> []
        | Some body -> count_missing_block body)
    | Ast.While (condition, body, _) ->
        count_missing_expression condition @ count_missing_block body
    | Ast.For (_, collection, body, _) ->
        count_missing_expression collection @ count_missing_block body
    | Ast.With (_, body, _) -> count_missing_block body
    | Ast.Errdefer body -> count_missing_block body
  and count_missing_block statements =
    List.fold_left
      (fun total statement -> total @ count_missing_statement statement)
      [] statements
  in
  let source =
    {pia|exception Boom

record Point:
    x: int
    y: int

enum Shape:
    Empty
    Dot(v: int)

def get(shape: Shape) -> int:
    match shape:
        case Dot(v):
            return v
        case Empty:
            return 0

def bump(value: int) -> int:
    return value + 1

def main() -> unit:
    let mut x = 1
    let point = Point(x=1, y=2)
    let shape = Dot(point.x)
    let some_value = Some(x)
    let none_value = None
    let ok_value = Ok(x)
    let err_value = Err("bad")
    assert(x > 0 and point.y == 2 or false)
    print(to_str(len([x, point.y])) + f"{x}-{get(shape)}")
    let matched = match some_value:
        case Some(v) if v > 0:
            bump(v)
        case _:
            0
    let tried = try:
        raise Boom
    case Boom:
        x = x + matched
    finally:
        print("cleanup")
    let add = fn(a: int, b: int = 2): a + b + x
    print(add(matched))
    print(tried)
    print(ok_value)
    print(err_value)
    print(none_value)
|pia}
  in
  let checked =
    try
      Some
        (Pia__Pia_driver.check_source ~source_name:"test.pia" ~contents:source
           ~options:
             {
               Pia__Pia_driver.release = false;
               unseal = [];
               legacy_visibility = false;
               no_expose_all = false;
             })
    with Pia__Check_error.Check_error _ -> None
  in
  match checked with
  | None -> check "synthetic type coverage source checks" false
  | Some checked_result ->
      let missing =
        List.fold_left
          (fun total (module_ : Pia__Check_driver.checked_module) ->
            total
            @ List.fold_left
                (fun total (func : Pia__Check_driver.checked_function) ->
                  total
                  @ count_missing_block
                      func.Pia__Check_driver.checked_function_body)
                [] module_.Pia__Check_driver.checked_functions
            @ List.fold_left
                (fun total (value : Pia__Check_driver.checked_value) ->
                  total
                  @ count_missing_expression
                      value.Pia__Check_driver.checked_value_expression)
                [] module_.Pia__Check_driver.checked_values)
          [] checked_result.Pia__Check_driver.modules
      in
      check_string "checker synthetic expression type coverage" "0"
        (match missing with [] -> "0" | labels -> String.concat "," labels)

let test_expression_type_reentrancy () =
  let module Hir = Pia__Hir in
  let options =
    {
      Pia__Pia_driver.release = false;
      unseal = [];
      legacy_visibility = false;
      no_expose_all = false;
    }
  in
  let check contents =
    try
      Some
        (Pia__Pia_driver.check_source ~source_name:"test.pia" ~contents ~options)
    with Pia__Check_error.Check_error _ -> None
  in
  let source_a =
    {pia|def probe(value: int) -> int:
    let f = fn(amount: int) -> int:
        return value + amount
    return f(1)

def main() -> unit:
    print(probe(0))
|pia}
  in
  let source_b =
    {pia|def probe(value: str) -> str:
    let f = fn(amount: str) -> str:
        return value + amount
    return f("x")

def main() -> unit:
    print(probe("y"))
|pia}
  in
  let closure_type_of checked_result =
    match checked_result with
    | None -> "<check failed>"
    | Some result -> (
        let functions =
          List.concat_map
            (fun (module_ : Pia__Check_driver.checked_module) ->
              module_.Pia__Check_driver.checked_functions)
            result.Pia__Check_driver.modules
        in
        let probe =
          List.find_opt
            (fun (func : Pia__Check_driver.checked_function) ->
              String.ends_with ~suffix:"probe"
                func.Pia__Check_driver.checked_function_info
                  .Pia__Check.func_qualified_name)
            functions
        in
        match probe with
        | None -> "<missing>"
        | Some probe_function -> (
            match
              List.map Hir.lower_statement
                probe_function.Pia__Check_driver.checked_function_body
            with
            | Hir.Let let_decl :: _ -> (
                match let_decl.Hir.let_value.Hir.type_ with
                | Some ty ->
                    Pia__Check_types.type_name (Pia__Check_types.prune ty)
                | None -> "<none>")
            | _ -> "<missing>"))
  in
  let checked_a = check source_a in
  let checked_b = check source_b in
  (* Lower both only after both compilations: the second compilation must
     not clear the first one's recorded expression types. *)
  check_string "expression types survive interleaved compilation (first)"
    "(amount: int) -> int"
    (closure_type_of checked_a);
  check_string "expression types survive interleaved compilation (second)"
    "(amount: str) -> str"
    (closure_type_of checked_b)

let test_complex_monomorphization () =
  let directory =
    Filename.concat (Filename.get_temp_dir_name ()) "pia-complex-mono-tests"
  in
  if not (Sys.file_exists directory) then Sys.mkdir directory 0o700;
  let source_path = Filename.concat directory "main.pia" in
  let source =
    {pia|def first[T](items: list[T]) -> T:
    return items[0]

def head[T](value: T) -> T:
    return value

def pick[T](value: option[T], default: T) -> T:
    match value:
        case Some(inner):
            return inner
        case None:
            return default

def main() -> unit:
    print(first([1, 2]))
    print(first(["a", "b"]))
    print(head([1, 2]))
    print(head((1, "a")))
    print(pick(Some("z"), "?"))
|pia}
  in
  let channel = open_out_bin source_path in
  Fun.protect
    ~finally:(fun () -> close_out_noerr channel)
    (fun () -> output_string channel source);
  match
    Pia.build_source ~source_name:source_path ~contents:source
      ~options:Pia.Driver.default_options ()
  with
  | Error diagnostics ->
      check "complex monomorphization build" false;
      prerr_endline (Diagnostic.render_all diagnostics)
  | Ok artifact ->
      let generated_c =
        let channel = open_in_bin (artifact ^ ".c") in
        Fun.protect
          ~finally:(fun () -> close_in_noerr channel)
          (fun () -> really_input_string channel (in_channel_length channel))
      in
      check "complex monomorphization clones emitted for nested type arguments"
        (string_contains generated_c "first__mono_int"
        && string_contains generated_c "first__mono_str"
        && string_contains generated_c "pick__mono_str"
        && string_contains generated_c "head__mono_list__int"
        && string_contains generated_c "head__mono_tuple__int__str");
      let output_path = artifact ^ ".test.log" in
      let status =
        Sys.command
          (Filename.quote artifact ^ " > " ^ Filename.quote output_path)
      in
      let output =
        let channel = open_in_bin output_path in
        Fun.protect
          ~finally:(fun () -> close_in_noerr channel)
          (fun () -> really_input_string channel (in_channel_length channel))
      in
      check_string "complex monomorphization clones output"
        "1\na\n[1, 2]\n(1, a)\nz\n" output;
      check "complex monomorphization clones run" (status = 0)

let test_runtime_extraction () =
  let directory =
    Filename.concat (Filename.get_temp_dir_name ()) "pia-runtime-extract-tests"
  in
  if not (Sys.file_exists directory) then Sys.mkdir directory 0o700;
  let source_path = Filename.concat directory "main.pia" in
  let source = "def main() -> unit:\n    print(\"hello, pia\")\n" in
  let channel = open_out_bin source_path in
  Fun.protect
    ~finally:(fun () -> close_out_noerr channel)
    (fun () -> output_string channel source);
  match
    Pia.build_source ~source_name:source_path ~contents:source
      ~options:Pia.Driver.default_options ()
  with
  | Error diagnostics ->
      check "runtime extraction program builds" false;
      prerr_endline (Diagnostic.render_all diagnostics)
  | Ok artifact ->
      let generated_c =
        let generated_c_path = artifact ^ ".c" in
        let channel = open_in_bin generated_c_path in
        Fun.protect
          ~finally:(fun () -> close_in_noerr channel)
          (fun () -> really_input_string channel (in_channel_length channel))
      in
      let runtime_header =
        let candidates =
          [ "runtime/pia_runtime.h"; "../../../runtime/pia_runtime.h" ]
        in
        match List.find_opt (fun path -> Sys.file_exists path) candidates with
        | Some path ->
            let channel = open_in_bin path in
            Fun.protect
              ~finally:(fun () -> close_in_noerr channel)
              (fun () ->
                really_input_string channel (in_channel_length channel))
        | None -> ""
      in
      let output_path = artifact ^ ".test.log" in
      let status =
        Sys.command
          (Filename.quote artifact ^ " > " ^ Filename.quote output_path)
      in
      let output =
        let channel = open_in_bin output_path in
        Fun.protect
          ~finally:(fun () -> close_in_noerr channel)
          (fun () -> really_input_string channel (in_channel_length channel))
      in
      check "runtime extraction program builds and runs" (status = 0);
      check_string "runtime extraction program output" "hello, pia\n" output;
      check "runtime extraction generated C includes external header"
        (String.starts_with ~prefix:"#include \"pia_runtime.h\"" generated_c);
      check "runtime extraction generated C does not embed runtime definitions"
        ((not (string_contains generated_c "struct PiaDict {"))
        && not (string_contains generated_c "PValue pia_trim(PValue value) {"));
      check "runtime extraction header declares PiaDict"
        (string_contains runtime_header "struct PiaDict {")

let test_result_ext () =
  let open Result_ext in
  let computation =
    let* value = Ok 2 in
    let+ result = Ok (value + 3) in
    result
  in
  check "result monadic bindings" (computation = Ok 5);
  let accumulated =
    sequence [ Ok 1; Error [ "left" ]; Ok 2; Error [ "right" ] ]
  in
  check "result accumulates errors" (accumulated = Error [ "left"; "right" ]);
  let traversed =
    traverse
      (fun value -> if value = 2 then Error [ "two" ] else Ok value)
      [ 1; 2; 3 ]
  in
  check "result traverse reports errors" (traversed = Error [ "two" ])

let test_reserved () =
  let rendered =
    Reserved.diagnostic Reserved.CapacityAttenuation |> Diagnostic.render
  in
  check "reserved diagnostic is explicit"
    (string_contains rendered "E_UNIMPLEMENTED");
  check "reserved name" (Reserved.name Reserved.ClosedModules = "closed_modules");
  check "reserved phase"
    (Pia.Phase.name (Reserved.phase Reserved.SupplyChainTrust) = "trust")

let test_ast () =
  let open Pia__Ast in
  let expression =
    Match
      ( Variable "value",
        [
          {
            pattern = ConstructorPattern ("Some", [ VariablePattern "x" ]);
            guard = None;
            body = [ Expr (Variable "x") ];
            span = None;
          };
          {
            pattern = AnyPattern;
            guard = None;
            body = [ Expr (Literal UnitLiteral) ];
            span = None;
          };
        ] )
  in
  match expression with
  | Match (_, [ _; _ ]) -> check "ast match construction" true
  | _ -> check "ast match construction" false

let test_sha256 () =
  check_string "sha256 known vector"
    "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
    (Pia__Sha256.sha256_hex "abc")

let check_ok name source =
  match
    Pia.check_source ~source_name:"test.pia" ~contents:source
      ~options:Pia.Driver.default_options ()
  with
  | Ok () -> check name true
  | Error diagnostics ->
      check name false;
      prerr_endline (Diagnostic.render_all diagnostics)

let expect_error name expected_code source =
  match
    Pia.check_source ~source_name:"test.pia" ~contents:source
      ~options:Pia.Driver.default_options ()
  with
  | Ok () ->
      check name false;
      Printf.eprintf "  expected error %s, got success\n" expected_code
  | Error diagnostics ->
      let passed =
        List.exists
          (fun reported -> reported.Diagnostic.code = expected_code)
          diagnostics
      in
      check name passed;
      if not passed then prerr_endline (Diagnostic.render_all diagnostics)

let test_core_language () =
  check_ok "records enums match guards fstrings and immutable lets"
    {pia|
#[expose: main]

record Config:
    host: str
    port: int = 443

enum Color:
    Red
    Blue(int, str)
    Green(name: str)

def classify(color: Color) -> str:
    match color:
        case Red:
            return "red"
        case Blue(n, s) if n > 0:
            return s
        case Blue(_, _):
            return "blue"
        case Green("x"):
            return "x"
        case _:
            return "other"

def main() -> unit:
    let cfg = Config(host="api.example.com")
    print(f"host={cfg.host} port={cfg.port}")
    print(classify(Blue(1, "ok")))
|pia};
  check_ok "control flow lists options results tuples bytes and shadowing"
    {pia|
def main() -> unit:
    let mut total = 0
    for item in [1, 2, 3]:
        total = total + item
    while total < 10:
        total = total + 1
    if total == 10:
        print("ten")
    elif total == 6:
        print("six")
    else:
        print("other")
    let total = total + 1
    match Some(total):
        case Some(value):
            print(value)
        case None:
            print(0)
    match Ok("ok"):
        case Ok(message):
            print(message)
        case Err(error):
            print(error)
    let pair = (1, "x")
    match pair:
        case (number, text):
            print(to_str(number) + text)
        case _:
            unit
    let raw = b"\x01\x02"
    print(len(raw) + total)
|pia}

let test_conditional_expression () =
  check_ok "conditional expression"
    "def main() -> unit:\n\
    \    let x = \"yes\" if 1 == 1 else \"no\"\n\
    \    print(x)"

let test_declassify_named_arguments () =
  check_ok "declassify named reason and authority"
    "#[data: secret]\n\
     API_KEY = \"x\"\n\n\
     def main() -> unit:\n\
    \    print(declassify(API_KEY, reason=\"audit\", authority=\"owner\"))"

let test_language_extensions () =
  check_ok "recursive or-patterns guards exhaustiveness field assignment"
    {pia|
record User:
    name: str
    age: int

enum Shape:
    Empty
    One(int)
    Two(int, int)

def classify(shape: Shape) -> int:
    match shape:
        case Empty | One(_):
            return 0
        case Two(1 | 2, _):
            return 1
        case Two(_, _):
            return 2

def main() -> unit:
    let mut user = User(name="before", age=1)
    user.name = "after"
    user.age = user.age + 1
    print(user)
    print(classify(Two(1, 3)))
    match 2:
        case 1 | 2 | 3 if user.age == 2:
            print("or")
        case _:
            print("no")
|pia}

let test_named_payload_matching () =
  check_ok "named enum payload matching reorders fields"
    {pia|
enum Shape:
    Named(value: int, label: str, extra: bool)
    Other

def inspect(shape: Shape) -> int:
    match shape:
        case Named(label="x", value=number, extra=_):
            return number
        case Named(extra=_, label=_, value=number):
            return number + 1
        case Other:
            return 0

def main() -> unit:
    print(inspect(Named(value=2, label="x", extra=true)))
|pia};
  check_ok "named record exception matching reorders fields"
    {pia|
record Config:
    host: str
    port: int = 443

exception PermissionError(message: str, code: int)
exception Other

def main() -> unit:
    match Config(host="api", port=8080):
        case Config(port=port, host=host):
            print(host)
            print(port)
        case _:
            unit
    try:
        raise PermissionError("denied", 3)
    case PermissionError(code=code, message=message) if code > 0:
        print(message)
        print(code)
    case Other:
        unit
    case _:
        unit
|pia};
  expect_error "named matching rejects duplicate fields"
    "E_MATCH_PATTERN_FIELD_DUPLICATE"
    {pia|
record R:
    a: int
    b: int
def main() -> unit:
    match R(1, 2):
        case R(a=x, a=y, b=_):
            unit
        case _:
            unit
|pia};
  expect_error "named matching rejects unknown fields" "E_MATCH_PATTERN_FIELD"
    {pia|
record R:
    a: int
def main() -> unit:
    match R(1):
        case R(b=x):
            unit
        case _:
            unit
|pia};
  expect_error "named matching rejects type conflicts" "E_TYPE_MISMATCH"
    {pia|
record R:
    a: int
def main() -> unit:
    match R(1):
        case R(a="x"):
            unit
        case _:
            unit
|pia}

let test_first_class_functions () =
  check_ok "first-class function references calls shadowing"
    {pia|
def inc(x: int) -> int:
    return x + 1

def dec(x: int) -> int:
    return x - 1

def apply(f: int -> int, value: int) -> int:
    return f(value)

def main() -> unit:
    let f = inc
    let mut g = f
    g = dec
    print(apply(f, 1))
    print(g(1))
    let apply = 1
    let _unused = apply
|pia}

let test_string_builtins () =
  check_ok "pure string library"
    {pia|
from std_string import trim, lower, upper, starts_with, ends_with, replace, split, join

def main() -> unit:
    print(trim("  hello \n"))
    print(lower("AbC") + upper("aBc"))
    print(ends_with("hello", "lo"))
    print(starts_with("hello", "he"))
    print(replace("a,b,c", ",", "::"))
    print(split("a,b,,c", ","))
    print(join(["a", "b", "c"], " | "))
    print(len(split("a\0b", "\0")))
|pia};
  let parsed =
    Pia__Parser.parse_source ~file:"test.pia"
      "#[expose: main]\n\
       from std_string import trim\n\n\
       def main() -> unit:\n\
      \    print(trim(\" x \"))"
  in
  check "module attributes survive leading import"
    (List.exists
       (fun (attribute : Pia__Ast.attribute) -> attribute.name = "expose")
       parsed.attributes)

let test_type_aliases () =
  check_ok "type aliases nested expansion shadowing"
    {pia|
type UserId = int
type Pair = (int, str)
type MaybeUser = option[UserId]

def id(user: UserId) -> UserId:
    return user

def main() -> unit:
    let UserId = 1
    let pair: Pair = (UserId, "x")
    let maybe: MaybeUser = Some(id(UserId))
    print(pair)
    print(maybe)
|pia};
  check_ok "user-defined generic type aliases"
    {pia|
type Pair[A, B] = (A, B)
type Strings[T] = list[T]
type Maybe[T] = option[T]
type Boxed[T] = T

def main() -> unit:
    let pair: Pair[int, str] = (1, "x")
    let strings: Strings[int] = [1, 2]
    let value: Maybe[int] = Some(1)
    let boxed: Boxed[int] = 1
    print(pair)
    print(strings)
    print(value)
    print(boxed)
|pia};
  expect_error "generic alias duplicate type parameter" "E_TYPE_PARAM"
    "type Pair[T, T] = (T, T)";
  expect_error "generic alias unknown type parameter" "E_TYPE_UNKNOWN"
    "type Pair[T] = U";
  expect_error "generic alias arity" "E_TYPE_ARITY"
    "type Strings[T] = list[T]\n\n\
     def main() -> unit:\n\
    \    let x: Strings[int, str] = []\n\
    \    unit";
  expect_error "generic alias recursive rejected" "E_TYPE_ALIAS_CYCLE"
    "type Loop[T] = Loop[T]";
  expect_error "generic alias conflict" "E_TYPE_MISMATCH"
    "type Strings[T] = list[T]\n\n\
     def main() -> unit:\n\
    \    let x: Strings[int] = [\"x\"]\n\
    \    unit"

let test_index_assignment () =
  check_ok "mutable list element assignment"
    {pia|
def main() -> unit:
    let mut items = [1, 2, 3]
    let mut index = 0
    items[index] = items[index] + 10
    index = index + 1
    items[index] = index + 10
    print(items)
|pia}

let test_full_or_patterns () =
  check_ok "or-patterns shared bindings types order guard"
    {pia|
enum Shape:
    One(int)
    Two(int)
    Other

def main() -> unit:
    match One(1):
        case One(value) | Two(value):
            print(value)
        case Other:
            print(0)
    match Two(2):
        case One(value) | Two(value) if value == 2:
            print("guard")
        case _:
            print("no")
|pia};
  check_ok "nested shared or patterns constructor list tuple named"
    {pia|
enum Box:
    A(option[int])
    Named(value: int, label: int)

def main() -> unit:
    match [A(Some(1))]:
        case [A(Some(value) | Some(value))]:
            print(value)
        case _:
            unit
    match (1, 2):
        case (value | value, _):
            print(value)
    match A(Some(1)):
        case A(Some(value) | Some(value)) if value > 0:
            print(value)
        case _:
            unit
    match Named(1, 2):
        case Named(value=value | value, label=_):
            print(value)
        case _:
            unit
|pia};
  expect_error "nested or patterns reject mismatched bindings"
    "E_MATCH_PATTERN_VARS"
    {pia|
def main() -> unit:
    match [1]:
        case [left] | [right]:
            print(left)
        case _:
            unit
|pia}

let test_recursive_exhaustiveness () =
  check_ok "recursive constructor exhaustiveness"
    {pia|
enum Expr:
    Lit(int)
    Add(Expr, Expr)

record Config:
    value: int

def render(value: option[option[int]]) -> unit:
    match value:
        case None: unit
        case Some(None): unit
        case Some(Some(_)):
            unit

def render_expr(value: Expr) -> unit:
    match value:
        case Lit(_): unit
        case Add(Lit(_), _): unit
        case Add(_, _):
            unit

def render_or(value: option[int]) -> unit:
    match value:
        case None: unit
        case Some(0) | Some(1) | Some(_):
            unit

def main() -> unit:
    unit
|pia};
  expect_error "recursive constructor non exhaustive" "E_MATCH_NON_EXHAUSTIVE"
    {pia|
def main() -> unit:
    let value = Some(Some(1))
    match value:
        case None: unit
        case Some(Some(_)):
            unit
|pia};
  expect_error "nested constructor non exhaustive" "E_MATCH_NON_EXHAUSTIVE"
    {pia|
enum Expr:
    Lit(int)
    Add(Expr, Expr)
def main() -> unit:
    match Lit(1):
        case Lit(_): unit
        case Add(Lit(_), _):
            unit
|pia};
  check_ok "recursive list exhaustiveness"
    {pia|
def render(items: list[int]) -> unit:
    match items:
        case []: unit
        case [value]: unit
        case [first, second, ...rest]: unit

def render_nested(items: list[(int, int)]) -> unit:
    match items:
        case []: unit
        case [(left, right), ...rest]: unit
        case _:
            unit

def main() -> unit:
    unit
|pia};
  expect_error "recursive list non exhaustive missing singleton"
    "E_MATCH_NON_EXHAUSTIVE"
    {pia|
def render(items: list[int]) -> unit:
    match items:
        case []: unit
        case [first, second, ...rest]: unit
def main() -> unit:
    unit
|pia}

let test_rest_patterns () =
  check_ok "list rest patterns typecheck"
    {pia|
def render(items: list[int]) -> unit:
    match items:
        case [...all]:
            print(all)
        case [first, ...rest]:
            print(first)
            print(rest)
        case _:
            unit

def render_two(items: list[int]) -> unit:
    match items:
        case [first, second, ...rest]:
            print(first)
            print(second)
            print(rest)
        case _:
            print("other")

def main() -> unit:
    unit
|pia};
  expect_error "rest pattern rejects trailing items" "E_MATCH_PATTERN"
    {pia|
def main() -> unit:
    match [1]:
        case [...rest, last]:
            unit
        case _:
            unit
|pia};
  expect_error "rest pattern rejects element type conflict" "E_TYPE_MISMATCH"
    {pia|
def main() -> unit:
    match [1]:
        case [first, ...rest]:
            print(rest + ["x"])
        case _:
            unit
|pia};
  let directory =
    Filename.concat (Filename.get_temp_dir_name ()) "pia-rest-patterns"
  in
  if not (Sys.file_exists directory) then Sys.mkdir directory 0o700;
  let source_path = Filename.concat directory "main.pia" in
  let source =
    {pia|
def render(items: list[int]) -> unit:
    match items:
        case []:
            print("empty")
        case [first, ...rest]:
            print(first)
            print(rest)
        case _:
            unit

def render_two(items: list[int]) -> unit:
    match items:
        case [first, second, ...rest]:
            print(first)
            print(second)
            print(rest)
        case [...all]:
            print(all)
        case _:
            print("other")

def main() -> unit:
    render([])
    render([1])
    render([1, 2, 3])
    render_two([])
    render_two([1])
    render_two([1, 2])
    render_two([1, 2, 3, 4])
    match [1, 2]:
        case [1 | 2, ...rest]:
            print(rest)
        case _:
            unit
|pia}
  in
  match
    Pia.build_source ~source_name:source_path ~contents:source
      ~options:Pia.Driver.default_options ()
  with
  | Error diagnostics ->
      check "rest pattern generated C builds" false;
      prerr_endline (Diagnostic.render_all diagnostics)
  | Ok artifact ->
      let log_path = artifact ^ ".test.log" in
      let status =
        Sys.command
          (Filename.quote artifact ^ " > " ^ Filename.quote log_path ^ " 2>&1")
      in
      let output =
        let channel = open_in_bin log_path in
        Fun.protect
          ~finally:(fun () -> close_in_noerr channel)
          (fun () -> really_input_string channel (in_channel_length channel))
      in
      check "rest pattern generated C builds" (Sys.file_exists artifact);
      check "rest pattern generated C runs" (status = 0);
      check_string "rest pattern generated C output"
        (String.concat "\n"
           [
             "empty";
             "1";
             "[]";
             "1";
             "[2, 3]";
             "[]";
             "[1]";
             "1";
             "2";
             "[]";
             "1";
             "2";
             "[3, 4]";
             "[2]";
             "";
           ])
        output;
      if status <> 0 then prerr_endline output

let test_generic_exceptions () =
  check_ok
    "user-defined generic exception construction matching payload inference"
    {pia|
exception Box[T](value: T, label: str)
exception One[T](T)
exception Either[T](left: T, right: T)

def main() -> unit:
    try:
        raise Box(value=1, label="x")
    case Box(value=value, label=label):
        print(value + 1)
        print(label)
    try:
        raise One("x")
    case One(value):
        print(value + "y")
    try:
        raise Either(1, 2)
    case Either(left=left, right=right):
        print(left + right)
    try:
        raise Box("x", "y")
    case Box(value=value, label=_):
        print(value + "z")
|pia};
  expect_error "generic exception duplicate type parameter" "E_TYPE_PARAM"
    "exception Box[T, T](T)";
  expect_error "generic exception unknown type parameter" "E_TYPE_UNKNOWN"
    "exception Box[T](U)";
  expect_error "generic exception payload conflict" "E_TYPE_MISMATCH"
    "exception Box[T](T, T)\n\n\
     def main()->unit:\n\
    \    try:\n\
    \        raise Box(1, \"x\")\n\
    \    case _:\n\
    \        unit";
  expect_error "generic exception matching conflict" "E_TYPE_MISMATCH"
    "exception Box[T](T)\n\n\
     def main()->unit:\n\
    \    try:\n\
    \        raise Box(1)\n\
    \    case Box(_):\n\
    \        1\n\
    \    case _:\n\
    \        \"x\""

let test_try_exceptions () =
  check_ok "try case nested payload guards shared or patterns return"
    {pia|
exception PermissionError(str, int)
exception Other

def inside_try() -> int:
    let mut changed = 1
    let result = try:
        changed = 2
        raise PermissionError("denied", 3)
    case PermissionError(message, code) if code > 0:
        print(message)
        changed + code
    case _:
        0
    return result

def main() -> unit:
    let mut value = 1
    let output = try:
        value = 2
        raise PermissionError("x", 4)
    case PermissionError("x", 1) | PermissionError("x", 4):
        value + 1
    case PermissionError(_, _):
        0
    case Other:
        0
    case _:
        print("unreached")
        0
    print(output)
    print(inside_try())
    let nested = try:
        try:
            raise Other
        case PermissionError(_, _):
            1
        case _:
            raise PermissionError("nested", 5)
    case PermissionError(message, code):
        print(message)
        code
    case Other:
        0
    case _:
        0
    print(nested)
|pia}

let test_errdefer () =
  let directory = Filename.temp_file "pia-errdefer" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "errdefer.pia" in
  let source =
    {pia|
exception E
exception F

def test(which: int) -> unit:
    errdefer:
        print("cleanup")
    print("start")
    if which == 1:
        raise E
    if which == 2:
        return
    print("normal")

def replacement() -> unit:
    errdefer:
        print("cleanup replace")
        raise F
    raise E

def nested() -> unit:
    errdefer:
        print("outer")
    errdefer:
        print("inner")
    raise E

def main() -> unit:
    test(0)
    try:
        test(1)
    case E:
        print("caught E")
    test(2)
    try:
        replacement()
    case F:
        print("caught replacement F")
    try:
        nested()
    case E:
        print("caught E")
|pia}
  in
  let source_channel = open_out_bin source_name in
  Fun.protect
    ~finally:(fun () -> close_out_noerr source_channel)
    (fun () -> output_string source_channel source);
  match
    Pia.build_source ~source_name ~contents:source
      ~options:Pia.Driver.default_options ()
  with
  | Error diagnostics ->
      check "errdefer generated C builds" false;
      prerr_endline (Diagnostic.render_all diagnostics)
  | Ok artifact ->
      let output_path = artifact ^ ".test.log" in
      let status =
        Sys.command
          (Filename.quote artifact ^ " > " ^ Filename.quote output_path
         ^ " 2>&1")
      in
      let output =
        let channel = open_in_bin output_path in
        Fun.protect
          ~finally:(fun () -> close_in_noerr channel)
          (fun () -> really_input_string channel (in_channel_length channel))
      in
      check "errdefer generated C builds" true;
      check "errdefer generated C runs" (status = 0);
      check_string "errdefer normal raise return replacement nested order"
        (String.concat "\n"
           [
             "start";
             "normal";
             "start";
             "cleanup";
             "caught E";
             "start";
             "cleanup replace";
             "caught replacement F";
             "inner";
             "outer";
             "caught E";
             "";
           ])
        output;
      if status <> 0 then prerr_endline output

let test_finally () =
  check_ok "finally checked"
    {pia|
exception E
def value() -> int:
    try:
        return 1
    case E:
        return 2
    finally:
        print("cleanup")
def main() -> unit:
    unit
|pia};
  let directory =
    Filename.concat (Filename.get_temp_dir_name ()) "pia-finally-tests"
  in
  if not (Sys.file_exists directory) then Sys.mkdir directory 0o700;
  let source_path = Filename.concat directory "main.pia" in
  let source =
    {pia|
exception E
exception F

def value() -> int:
    try:
        print("value body")
        return 7
    case E:
        return 8
    finally:
        print("value cleanup")

def called() -> unit:
    try:
        try:
            return
        case E:
            unit
        finally:
            print("called inner cleanup")
    case E:
        unit
    finally:
        print("called outer cleanup")

def main() -> unit:
    try:
        print("body")
        raise E
    case E:
        print("case")
    finally:
        print("cleanup")
    print(value())
    called()
    try:
        try:
            raise F
        case E:
            unit
        finally:
            print("inner finally")
    case F:
        print("outer caught")
    finally:
        print("outer finally")
|pia}
  in
  match
    Pia.build_source ~source_name:source_path ~contents:source
      ~options:Pia.Driver.default_options ()
  with
  | Error diagnostics ->
      check "finally generated C builds" false;
      prerr_endline (Diagnostic.render_all diagnostics)
  | Ok artifact ->
      let log_path = artifact ^ ".test.log" in
      let status =
        Sys.command
          (Filename.quote artifact ^ " > " ^ Filename.quote log_path ^ " 2>&1")
      in
      let output =
        let channel = open_in_bin log_path in
        Fun.protect
          ~finally:(fun () -> close_in_noerr channel)
          (fun () -> really_input_string channel (in_channel_length channel))
      in
      check "finally generated C builds" (Sys.file_exists artifact);
      check "finally generated C runs" (status = 0);
      check_string "finally generated C output"
        (String.concat "\n"
           [
             "body";
             "case";
             "cleanup";
             "value body";
             "value cleanup";
             "7";
             "called inner cleanup";
             "called outer cleanup";
             "inner finally";
             "outer caught";
             "outer finally";
             "";
           ])
        output;
      if status <> 0 then prerr_endline output

let test_nested_field_assignment () =
  check_ok "nested mutable record field assignment"
    {pia|
record Inner:
    value: int
record Middle:
    inner: Inner
    name: str
record Outer:
    middle: Middle

def main() -> unit:
    let mut value = Outer(middle=Middle(inner=Inner(value=1), name="a"))
    value.middle.inner.value = 4
    value.middle.name = "b"
    print(value)
|pia}

let test_opaque () =
  check_ok "generic opaque nominal type inside defining module"
    {pia|
#[expose: Box, make, use]

opaque Box[T]

def make[T](value: T) -> Box[T]:
    return Box()

def use[T](value: Box[T]) -> unit:
    unit

def main() -> unit:
    let value = make(1)
    use(value)
|pia};
  (match
     Pia.contract_source ~source_name:"test.pia"
       ~contents:
         "#[expose: Box, make]\n\
          opaque Box[T]\n\
          def make[T](value: T) -> Box[T]:\n\
         \    return Box()"
       ~options:Pia.Driver.default_options ()
   with
  | Ok rendered ->
      check "generic opaque contract type params"
        (string_contains rendered "\"kind\":\"opaque\""
        && string_contains rendered "\"type_params\":[\"T\"]"
        && string_contains rendered "\"type_signature\":\"Box[T]\"")
  | Error diagnostics ->
      check "generic opaque contract type params" false;
      prerr_endline (Diagnostic.render_all diagnostics));
  check_ok "opaque nominal type inside defining module"
    {pia|
#[expose: Token, make, use]

opaque Token

def make() -> Token:
    return Token()

def use(value: Token) -> int:
    return 1

def main() -> unit:
    print(use(make()))
|pia};
  match
    Pia.contract_source ~source_name:"test.pia"
      ~contents:
        {pia|
#[expose: Token, make]
opaque Token
def make() -> Token:
    return Token()
|pia}
      ~options:Pia.Driver.default_options ()
  with
  | Ok rendered ->
      check "opaque contract"
        (string_contains rendered "\"kind\":\"opaque\""
        && string_contains rendered "\"constructors\":[]")
  | Error diagnostics ->
      check "opaque contract" false;
      prerr_endline (Diagnostic.render_all diagnostics)

let test_checked_integer_arithmetic () =
  let directory = Filename.temp_file "pia-checked-int" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "checked_int.pia" in
  let log_path = source_name ^ ".test.log" in
  let run_source name source =
    let source_path = Filename.concat directory name in
    let artifact_path =
      match Filename.chop_suffix_opt ~suffix:".pia" source_path with
      | Some base -> base ^ ".exe"
      | None -> source_path ^ ".exe"
    in
    let source_channel = open_out_bin source_path in
    Fun.protect
      ~finally:(fun () -> close_out_noerr source_channel)
      (fun () -> output_string source_channel source);
    match
      Pia.build_source ~source_name:source_path ~contents:source
        ~options:Pia.Driver.default_options ()
    with
    | Error diagnostics ->
        check name false;
        prerr_endline (Diagnostic.render_all diagnostics);
        (1, "")
    | Ok artifact ->
        let output_log = artifact ^ ".test.log" in
        let status =
          Sys.command
            (Filename.quote artifact ^ " > " ^ Filename.quote output_log
           ^ " 2>&1")
        in
        let output =
          let channel = open_in_bin output_log in
          Fun.protect
            ~finally:(fun () -> close_in_noerr channel)
            (fun () -> really_input_string channel (in_channel_length channel))
        in
        let _ = artifact_path in
        let _ = log_path in
        (status, output)
  in
  let positive_status, positive_output =
    run_source "positive.pia"
      "def main() -> unit:\n\
      \    print(1 + 2)\n\
      \    print(5 - 3)\n\
      \    print(4 * 3)\n\
      \    print(8 / 2)\n\
      \    print(8 % 3)\n\
      \    print(-1)"
  in
  check "checked integer arithmetic succeeds" (positive_status = 0);
  check_string "checked integer arithmetic output"
    (String.concat "\n" [ "3"; "2"; "12"; "4"; "2"; "-1"; "" ])
    positive_output;
  let overflow_source =
    "def main() -> unit:\n\
    \    let value = 4611686018427387903\n\
    \    print(value * value)"
  in
  let overflow_status, overflow_output =
    run_source "overflow.pia" overflow_source
  in
  check "checked integer overflow rejected at runtime" (overflow_status <> 0);
  check "checked integer overflow diagnostic"
    (string_contains overflow_output "integer overflow");
  check "checked integer overflow has no wraparound output"
    (not (string_contains overflow_output "1\n"))

let test_int64_and_checked_conversion () =
  let directory = Filename.temp_file "pia-numeric" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let write_file path contents =
    let channel = open_out_bin path in
    Fun.protect
      ~finally:(fun () -> close_out_noerr channel)
      (fun () -> output_string channel contents)
  in
  let run_case name source =
    let case_source = Filename.concat directory (name ^ ".pia") in
    let artifact =
      match Filename.chop_suffix_opt ~suffix:".pia" case_source with
      | Some base -> base ^ ".exe"
      | None -> case_source ^ ".exe"
    in
    let case_log = artifact ^ ".test.log" in
    write_file case_source source;
    match
      Pia.build_source ~source_name:case_source ~contents:source
        ~options:Pia.Driver.default_options ()
    with
    | Error diagnostics ->
        check name false;
        prerr_endline (Diagnostic.render_all diagnostics);
        (1, "")
    | Ok _ ->
        let status =
          Sys.command
            (Filename.quote artifact ^ " > " ^ Filename.quote case_log ^ " 2>&1")
        in
        let output =
          let channel = open_in_bin case_log in
          Fun.protect
            ~finally:(fun () -> close_in_noerr channel)
            (fun () -> really_input_string channel (in_channel_length channel))
        in
        (status, output)
  in
  let int64_status, int64_output =
    run_case "int64"
      {pia|
def main() -> unit:
    let min = -9223372036854775807 - 1
    let max = 9223372036854775807
    print(min)
    print(max)
    match max:
        case 9223372036854775807:
            print("max pattern")
        case _:
            print("wrong")
    print(to_int(to_float("-9223372036854775808")))
|pia}
  in
  check "int64 literals runtime match conversion" (int64_status = 0);
  check_string "int64 literals runtime match conversion output"
    (String.concat "\n"
       [
         "-9223372036854775808";
         "9223372036854775807";
         "max pattern";
         "-9223372036854775808";
         "";
       ])
    int64_output;
  let valid_status, valid_output =
    run_case "valid_numeric"
      "def main() -> unit:\n\
      \    print(to_int(\"+1\"))\n\
      \    print(to_int(\"-1\"))\n\
      \    print(to_float(\"1e3\"))\n\
      \    print(to_int(\"1\"))"
  in
  check "numeric conversion valid forms" (valid_status = 0);
  check "numeric conversion valid output" (valid_output = "1\n-1\n1000\n1\n");
  let invalid_sources =
    [
      ("integer_overflow", "print(to_int(\"999999999999999999999999999999\"))");
      ("integer_embedded_nul", "print(to_int(\"1\\0x\"))");
      ("integer_syntax", "print(to_int(\"1 \"))");
      ("float_embedded_nul", "print(to_float(\"1\\0x\"))");
      ("float_nan", "print(to_float(\"nan\"))");
      ("float_inf", "print(to_float(\"inf\"))");
      ("float_overflow", "print(to_float(\"1e9999\"))");
    ]
  in
  List.iter
    (fun (name, expression) ->
      let status, output =
        run_case name ("def main() -> unit:\n    " ^ expression)
      in
      check (name ^ " rejected") (status <> 0);
      check (name ^ " diagnostic") (string_contains output "pia runtime error"))
    invalid_sources

let test_user_defined_generics () =
  check_ok
    "user-defined generic functions independent recursive nested instantiations"
    {pia|
def id[T](value: T) -> T:
    return value

def wrap[T](value: T) -> option[T]:
    return Some(value)

def choose[T](condition: bool, left: T, right: T) -> T:
    if condition:
        return left
    return right

def repeat[T](value: T, count: int) -> T:
    if count == 0:
        return value
    return repeat(value, count - 1)

def main() -> unit:
    let number: int = id(1)
    let text: str = id("x")
    print(number + 1)
    print(text + "y")
    print(choose(true, 1, 2))
    print(choose(false, "a", "b"))
    match wrap(4):
        case Some(value):
            print(value + 1)
        case None:
            print(0)
    print(repeat(3, 2))
    print(repeat("ok", 2))
|pia}

let test_generic_records_enums () =
  check_ok
    "mixed named positional record construction preserves order reordering \
     defaults"
    {pia|
record Box[T]:
    value: T
    label: str = "x"
    count: int = 1

def main() -> unit:
    let leading_positional = Box("x", label="y")
    let named_reordered = Box(label="y", value=1)
    let defaults = Box(value="x", count=3)
    print(leading_positional.value + leading_positional.label)
    print(named_reordered.value)
    print(named_reordered.label)
    print(defaults.label)
    print(defaults.count)
|pia};
  expect_error "mixed construction duplicate"
    "E_TYPE_CONSTRUCTOR_FIELD_DUPLICATE"
    "record Box:\n\
    \    value: int\n\n\
     def main()->unit:\n\
    \    let x = Box(1, value=2)\n\
    \    unit";
  expect_error "mixed construction unknown" "E_TYPE_CONSTRUCTOR_FIELD_UNKNOWN"
    "record Box:\n\
    \    value: int\n\n\
     def main()->unit:\n\
    \    let x = Box(value=1, other=2)\n\
    \    unit";
  expect_error "mixed construction named then positional"
    "E_TYPE_CONSTRUCTOR_FIELD"
    "record Box:\n\
    \    value: int\n\
    \    label: str\n\n\
     def main()->unit:\n\
    \    let x = Box(value=1, \"x\")\n\
    \    unit";
  check_ok
    "user-defined generic records enums construction matching fields inference"
    {pia|
record Box[T]:
    value: T
    label: str = "x"

enum Choice[T]:
    Empty
    One(T)
    Named(value: T, label: str)

def get[T](value: Box[T]) -> T:
    return value.value

def choose[T](value: Choice[T], fallback: T) -> T:
    match value:
        case Empty:
            return fallback
        case One(inner):
            return inner
        case Named(value=inner, label=_):
            return inner

def main() -> unit:
    let number_box = Box(1)
    let text_box = Box(value="x", label="y")
    let number_choice: Choice[int] = One(2)
    let named_choice = Named(value="x", label="y")
    let nested = Box(Box(4))
    print(number_box.value)
    print(text_box.value + text_box.label)
    print(get(number_box))
    print(get(text_box))
    print(choose(number_choice, 3))
    print(choose(named_choice, "z"))
    match number_choice:
        case Empty:
            print(0)
        case One(value) | Named(value=value, label=_):
            print(value + 1)
    print(nested.value.value)
    let mut mutable_box = Box(5)
    mutable_box.value = 6
    print(mutable_box.value)
|pia};
  check_ok
    "generic records enums nested shared patterns named payload recursive"
    {pia|
record Pair[A, B]:
    left: A
    right: B

enum Tree[T]:
    Leaf
    Node(value: T, left: Tree[T], right: Tree[T])

def main() -> unit:
    let pair = Pair(1, "x")
    let tree = Node(value=1, left=Leaf, right=Node(value=2, left=Leaf, right=Leaf))
    match pair:
        case Pair(left=left | left, right="x" | "y"):
            print(left)
        case Pair(left=_, right=_):
            print(0)
    match tree:
        case Leaf:
            print(0)
        case Node(value=value, left=Leaf | Node(value=_, left=_, right=_), right=_):
            print(value)
|pia};
  expect_error "generic record duplicate type param" "E_TYPE_PARAM"
    "record Box[T, T]:\n    value: T";
  expect_error "generic enum duplicate type param" "E_TYPE_PARAM"
    "enum Box[T, T]:\n    Value(T)";
  expect_error "generic record unknown type param" "E_TYPE_UNKNOWN"
    "record Box[T]:\n    value: U";
  expect_error "generic enum unknown type param" "E_TYPE_UNKNOWN"
    "enum Box[T]:\n    Value(U)";
  expect_error "generic type arity" "E_TYPE_ARITY"
    "record Box[T]:\n\
    \    value: T\n\n\
     def main() -> unit:\n\
    \    let x: Box[int, str] = Box(1)\n\
    \    unit";
  expect_error "generic type missing args" "E_TYPE_ARITY"
    "record Box[T]:\n\
    \    value: T\n\n\
     def main() -> unit:\n\
    \    let x: Box = Box(1)\n\
    \    unit";
  expect_error "generic construction conflict" "E_TYPE_MISMATCH"
    "record Box[T]:\n\
    \    value: T\n\n\
     def main() -> unit:\n\
    \    let x: Box[int] = Box(\"x\")\n\
    \    unit";
  expect_error "generic construction conflict" "E_TYPE_MISMATCH"
    "enum Box[T]:\n\
    \    One(T)\n\
    \    Two(T)\n\n\
     def main() -> unit:\n\
    \    match One(1):\n\
    \        case One(value):\n\
    \            unit\n\
    \        case Two(value):\n\
    \            print(value + \"x\")";
  expect_error "generic matching conflict" "E_TYPE_MISMATCH"
    "enum Box[T]:\n\
    \    One(T)\n\n\
     def main() -> unit:\n\
    \    match One(1):\n\
    \        case One(value):\n\
    \            print(value + \"x\")";
  expect_error "generic named payload duplicate"
    "E_MATCH_PATTERN_FIELD_DUPLICATE"
    "enum Box[T]:\n\
    \    Named(value: T, label: str)\n\n\
     def main() -> unit:\n\
    \    match Named(value=1, label=\"x\"):\n\
    \        case Named(value=x, value=y, label=_):\n\
    \            unit";
  expect_error "generic named payload unknown" "E_MATCH_PATTERN_FIELD"
    "record Box[T]:\n\
    \    value: T\n\n\
     def main() -> unit:\n\
    \    match Box(1):\n\
    \        case Box(other=_):\n\
    \            unit";
  expect_error "generic non-exhaustive" "E_MATCH_NON_EXHAUSTIVE"
    "enum Box[T]:\n\
    \    Empty\n\
    \    One(T)\n\n\
     def main() -> unit:\n\
    \    match Empty:\n\
    \        case Empty:\n\
    \            unit";
  expect_error "generic record field type" "E_TYPE_MISMATCH"
    "record Box[T]:\n\
    \    value: T\n\n\
     def main() -> unit:\n\
    \    let x = Box(1)\n\
    \    print(x.value + \"x\")";
  expect_error "generic record field unknown" "E_TYPE_FIELD_UNKNOWN"
    "record Box[T]:\n\
    \    value: T\n\n\
     def main() -> unit:\n\
    \    let x = Box(1)\n\
    \    print(x.other)"

let test_user_defined_generic_c_backend () =
  let directory = Filename.temp_file "pia-generic" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "generic.pia" in
  let log_path = source_name ^ ".test.log" in
  let source =
    {pia|
record Box:
    value: int

def id[T](value: T) -> T:
    return value

def choose[T](condition: bool, left: T, right: T) -> T:
    if condition:
        return left
    return right

def main() -> unit:
    print(id(1))
    print(id("x"))
    print(id(1.5))
    print(id([1, 2]))
    print(id((1, "x")))
    print(id(Box(value=3)))
    print(id(Some(4)))
    print(choose(true, 1, 2))
    print(choose(false, "a", "b"))
|pia}
  in
  let source_channel = open_out_bin source_name in
  Fun.protect
    ~finally:(fun () -> close_out_noerr source_channel)
    (fun () -> output_string source_channel source);
  match
    Pia.build_source ~source_name ~contents:source
      ~options:Pia.Driver.default_options ()
  with
  | Error diagnostics ->
      check "generic C backend builds" false;
      prerr_endline (Diagnostic.render_all diagnostics)
  | Ok artifact ->
      let output_log = artifact ^ ".test.log" in
      let status =
        Sys.command
          (Filename.quote artifact ^ " > " ^ Filename.quote output_log ^ " 2>&1")
      in
      let output =
        let channel = open_in_bin output_log in
        Fun.protect
          ~finally:(fun () -> close_in_noerr channel)
          (fun () -> really_input_string channel (in_channel_length channel))
      in
      let _ = log_path in
      check "generic C backend builds" true;
      check "generic C backend runs" (status = 0);
      check_string "generic C backend output"
        (String.concat "\n"
           [
             "1";
             "x";
             "1.5";
             "[1, 2]";
             "(1, x)";
             "Box(value=3)";
             "Some(4)";
             "1";
             "b";
             "";
           ])
        output

let test_user_defined_generic_contract () =
  match
    Pia.contract_source ~source_name:"test.pia"
      ~contents:
        {pia|
#[expose: id, wrap]
def id[T](value: T) -> T:
    return value
def wrap[T](value: T) -> option[T]:
    return Some(value)
|pia}
      ~options:Pia.Driver.default_options ()
  with
  | Ok rendered ->
      check "generic contract type params rendering"
        (string_contains rendered "\"name\":\"id\""
        && string_contains rendered "\"type_signature\":\"(T) -> T\""
        && string_contains rendered "\"type_params\":[\"T\"]"
        && string_contains rendered "\"name\":\"value\",\"type\":\"T\""
        && string_contains rendered "\"type_signature\":\"(T) -> option[T]\"")
  | Error diagnostics ->
      check "generic contract type params rendering" false;
      prerr_endline (Diagnostic.render_all diagnostics)

let test_generic_record_enum_c_backend () =
  let directory = Filename.temp_file "pia-generic-types" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "generic_types.pia" in
  let source =
    {pia|
record Box[T]:
    value: T

enum Choice[T]:
    Empty
    One(T)
    Named(value: T, label: str)

def main() -> unit:
    let number = Box(1)
    let text = Box("x")
    print(number.value + 1)
    print(text.value)
    match One(2):
        case Empty:
            print(0)
        case One(value):
            print(value + number.value)
        case Named(value=value, label=_):
            print(value)
    match Named(value=3, label="x"):
        case Empty:
            print(0)
        case One(value):
            print(value)
        case Named(value=value, label=label):
            print(to_str(value) + label)
|pia}
  in
  let source_channel = open_out_bin source_name in
  Fun.protect
    ~finally:(fun () -> close_out_noerr source_channel)
    (fun () -> output_string source_channel source);
  match
    Pia.build_source ~source_name ~contents:source
      ~options:Pia.Driver.default_options ()
  with
  | Error diagnostics ->
      check "generic record enum C backend builds" false;
      prerr_endline (Diagnostic.render_all diagnostics)
  | Ok artifact ->
      let output_log = artifact ^ ".test.log" in
      let status =
        Sys.command
          (Filename.quote artifact ^ " > " ^ Filename.quote output_log ^ " 2>&1")
      in
      let output =
        let channel = open_in_bin output_log in
        Fun.protect
          ~finally:(fun () -> close_in_noerr channel)
          (fun () -> really_input_string channel (in_channel_length channel))
      in
      check "generic record enum C backend builds" true;
      check "generic record enum C backend runs" (status = 0);
      check_string "generic record enum C backend output"
        (String.concat "\n" [ "2"; "x"; "3"; "3x"; "" ])
        output

let test_generic_record_enum_contract () =
  let source =
    {pia|
#[expose: Box, Choice]
record Box[T]:
    value: T

enum Choice[T]:
    Empty
    One(T)
    Named(value: T, label: str)
|pia}
  in
  let render () =
    Pia.contract_source ~source_name:"test.pia" ~contents:source
      ~options:Pia.Driver.default_options ()
  in
  match render () with
  | Ok rendered -> (
      check "generic record enum contract type params fields constructors"
        (string_contains rendered "\"name\":\"Box\""
        && string_contains rendered "\"type_signature\":\"Box[T]\""
        && string_contains rendered "\"type_params\":[\"T\"]"
        && string_contains rendered "\"name\":\"value\",\"type\":\"T\""
        && string_contains rendered "\"name\":\"Choice\""
        && string_contains rendered "\"type_signature\":\"Choice[T]\""
        && string_contains rendered
             "\"name\":\"One\",\"params\":[{\"name\":\"arg0\",\"type\":\"T\"}]"
        && string_contains rendered
             "\"name\":\"Named\",\"params\":[{\"name\":\"value\",\"type\":\"T\"},{\"name\":\"label\",\"type\":\"str\"}]"
        );
      match render () with
      | Ok again ->
          check "generic record enum contract reproducible" (again = rendered)
      | Error _ -> check "generic record enum contract reproducible" false)
  | Error diagnostics ->
      check "generic record enum contract type params fields constructors" false;
      prerr_endline (Diagnostic.render_all diagnostics)

let test_where_clauses () =
  check_ok "where clauses register propagate infer checked constraints"
    {pia|
def ordered[T](left: T, right: T) -> T where T: Ordered:
    return left if left < right else right

def equal[T](left: T, right: T) -> bool where T: Eq:
    return left == right

def add[T](left: T, right: T) -> T where T: Num:
    return left + right

def render[T](value: T) -> str where T: Show:
    return to_str(value)

def duplicate[T](value: T) -> T where T: Clone:
    return clone(value)

def render_if_same[T](left: T, right: T) -> str where T: Eq, T: Show:
    return to_str(left) if left == right else to_str(right)

def caller[T](left: T, right: T) -> str where T: Eq, T: Show:
    return render_if_same(left, right)

def mixed[T, U](value: T, other: U) -> T where T: Clone, U: Show:
    let rendered = to_str(other)
    return clone(value)

def main() -> unit:
    print(ordered(1, 2))
    print(ordered("x", "y"))
    print(equal(1, 1))
    print(equal("x", "y"))
    print(add(1, 2))
    print(add(1.5, 2.5))
    print(render(1))
    print(render("x"))
    print(duplicate(1))
    print(duplicate("x"))
    print(render_if_same(1, 1))
    print(render_if_same("x", "y"))
    print(caller(1, 1))
    print(caller("x", "x"))
    print(mixed(1, "x"))
|pia};
  check_ok "where clauses can extend inline constraints without conflict"
    "def id[T: Ordered](a: T, b: T) -> T where T: Eq:\n\
    \    return a if a < b and a == b else b\n\n\
     def main()->unit:\n\
    \    print(id(1, 1))";
  expect_error "where rejects concrete type conflict" "E_TYPE_MISMATCH"
    "def equal[T](a: T, b: T) -> bool where T: Eq:\n\
    \    return a == b\n\n\
     def main()->unit:\n\
    \    print(equal(1, \"x\"))";
  expect_error "where rejects concrete invalid type" "E_TYPE_CONSTRAINT"
    "def equal[T](a: T, b: T) -> bool where T: Eq:\n\
    \    return a == b\n\n\
     def main()->unit:\n\
    \    let f = fn(a: int): a\n\
    \    print(equal(f, f))";
  expect_error "where rejects type argument conflict" "E_TYPE_MISMATCH"
    "def render_if_same[T](a: T, b: T) -> str where T: Eq, T: Show:\n\
    \    return to_str(a) if a == b else to_str(b)\n\n\
     def main()->unit:\n\
    \    print(render_if_same(1, \"x\"))";
  expect_error "where rejects ordered invalid concrete" "E_TYPE_CONSTRAINT"
    "def min[T](a: T, b: T) -> T where T: Ordered:\n\
    \    return a if a < b else b\n\n\
     def main()->unit:\n\
    \    print(min(unit, unit))";
  expect_error "where rejects num invalid concrete" "E_TYPE_CONSTRAINT"
    "def add[T](a: T, b: T) -> T where T: Num:\n\
    \    return a + b\n\n\
     def main()->unit:\n\
    \    print(add(\"x\", \"y\"))";
  expect_error "where rejects show invalid concrete" "E_TYPE_CONSTRAINT"
    "def render[T](value: T) -> str where T: Show:\n\
    \    return to_str(value)\n\n\
     def main()->unit:\n\
    \    let f = fn(a: int): a\n\
    \    print(render(f))";
  expect_error "where rejects clone invalid concrete" "E_TYPE_CONSTRAINT"
    "def duplicate[T](value: T) -> T where T: Clone:\n\
    \    return clone(value)\n\n\
     def main()->unit:\n\
    \    let f = fn(a: int): a\n\
    \    print(duplicate(f))";
  expect_error "where rejects caller missing bound" "E_TYPE_CONSTRAINT"
    "def equal[T](a: T, b: T) -> bool where T: Eq:\n\
    \    return a == b\n\
     def caller[T](a: T, b: T) -> bool:\n\
    \    return equal(a, b)";
  expect_error "where rejects caller wrong bound" "E_TYPE_CONSTRAINT"
    "def equal[T](a: T, b: T) -> bool where T: Eq:\n\
    \    return a == b\n\
     def caller[T](a: T, b: T) -> bool where T: Show:\n\
    \    return equal(a, b)";
  check_ok "where caller propagation accepted separately checked above"
    "def equal[T](a: T, b: T) -> bool where T: Eq:\n\
    \    return a == b\n\
     def caller[T](a: T, b: T) -> bool where T: Eq:\n\
    \    return equal(a, b)\n\
     def main()->unit:\n\
    \    print(caller(1, 1))";
  expect_error "where rejects unknown type parameter" "E_TYPE_CONSTRAINT"
    "def id[T](a: T) -> T where U: Eq:\n    return a";
  expect_error "where rejects unknown constraint" "E_TYPE_CONSTRAINT"
    "def id[T](a: T) -> T where T: Equal:\n    return a";
  expect_error "where rejects duplicate type parameter" "E_TYPE_PARAM"
    "def id[T, T](a: T) -> T where T: Eq:\n    return a";
  expect_error "where rejects duplicate constraint" "E_TYPE_CONSTRAINT"
    "def id[T](a: T) -> T where T: Eq, T: Eq:\n    return a";
  expect_error "where rejects inline and where duplicate" "E_TYPE_CONSTRAINT"
    "def id[T: Eq](a: T) -> T where T: Eq:\n    return a";
  expect_error "where rejects arity conflict" "E_TYPE_ARITY"
    "def equal[T](a: T, b: T) -> bool where T: Eq:\n\
    \    return a == b\n\n\
     def main()->unit:\n\
    \    print(equal(1, 1, 1))";
  let contract_contents =
    {pia|
#[expose: everything]
def everything[T](a: T, b: T) -> T where T: Ordered, T: Eq, T: Num, T: Show, T: Clone:
    return clone(a)
|pia}
  in
  let render_contract () =
    Pia.contract_source ~source_name:"test.pia" ~contents:contract_contents
      ~options:Pia.Driver.default_options ()
  in
  match render_contract () with
  | Ok rendered -> (
      check "where contract type_param_constraints all checked kinds"
        (string_contains rendered
           "\"name\":\"T\",\"constraints\":[\"Ordered\",\"Eq\",\"Num\",\"Show\",\"Clone\"]");
      check "where contract retains type_params"
        (string_contains rendered "\"type_params\":[\"T\"]");
      match render_contract () with
      | Ok again -> check "where contract reproducible" (again = rendered)
      | Error diagnostics ->
          check "where contract reproducible" false;
          prerr_endline (Diagnostic.render_all diagnostics))
  | Error diagnostics ->
      check "where contract type_param_constraints all checked kinds" false;
      prerr_endline (Diagnostic.render_all diagnostics)

let test_where_c_backend () =
  let directory = Filename.temp_file "pia-where" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "where.pia" in
  let source =
    {pia|
def ordered[T](left: T, right: T) -> T where T: Ordered:
    return left if left < right else right

def equal[T](left: T, right: T) -> bool where T: Eq:
    return left == right

def add[T](left: T, right: T) -> T where T: Num:
    return left + right

def render[T](value: T) -> str where T: Show:
    return to_str(value)

def duplicate[T](value: T) -> T where T: Clone:
    return clone(value)

def caller[T](left: T, right: T) -> str where T: Eq, T: Show:
    return render(left) if left == right else render(right)

def main() -> unit:
    print(ordered(1, 2))
    print(ordered("x", "y"))
    print(equal(1, 1))
    print(equal("x", "y"))
    print(add(1, 2))
    print(add(1.5, 2.5))
    print(render(1))
    print(render("x"))
    print(duplicate([1, 2]))
    print(caller(1, 1))
    print(caller("x", "x"))
|pia}
  in
  match
    Pia.build_source ~source_name ~contents:source
      ~options:Pia.Driver.default_options ()
  with
  | Error diagnostics ->
      check "where C backend builds" false;
      prerr_endline (Diagnostic.render_all diagnostics)
  | Ok artifact ->
      let log_path = artifact ^ ".test.log" in
      let status =
        Sys.command
          (Filename.quote artifact ^ " > " ^ Filename.quote log_path ^ " 2>&1")
      in
      let output =
        let channel = open_in_bin log_path in
        Fun.protect
          ~finally:(fun () -> close_in_noerr channel)
          (fun () -> really_input_string channel (in_channel_length channel))
      in
      check "where C backend builds" true;
      check "where C backend runs" (status = 0);
      check_string "where C backend output"
        (String.concat "\n"
           [
             "1";
             "x";
             "true";
             "false";
             "3";
             "4";
             "1";
             "x";
             "[1, 2]";
             "1";
             "x";
             "";
           ])
        output;
      if status <> 0 then prerr_endline output

let test_user_defined_trait_constraints () =
  check_ok
    "user-defined trait registration propagation inference dispatch \
     multi-method checked impls"
    {pia|
record Pair:
    value: int

trait Render:
    def render(value: Self) -> str
    def label(value: Self) -> str

impl Render for int:
    def render(value: int) -> str:
        return to_str(value)

    def label(value: int) -> str:
        return "int"

impl Render for Pair:
    def render(value: Pair) -> str:
        return to_str(value.value)

    def label(value: Pair) -> str:
        return "pair"

def render_it[T](value: T) -> str where T: Render:
    return render(value)

def render_with_label[T](value: T) -> str where T: Render:
    return render(value) + ":" + label(value)

def caller[T](value: T) -> str where T: Render:
    return render_with_label(value)

def main() -> unit:
    print(render(1))
    print(render(Pair(1)))
    let value = 1
    print(value.render())
    print(render_it(1))
    print(render_it(Pair(1)))
    print(render_it(1))
    print(render_it(Pair(1)))
    print(render_with_label(1))
    print(render_with_label(Pair(1)))
    print(caller(1))
    print(caller(Pair(1)))
|pia};
  expect_error "trait rejects concrete invalid type" "E_TYPE_CONSTRAINT"
    "trait Render:\n\
    \    def render(value: Self) -> str\n\
     impl Render for int:\n\
    \    def render(value: int) -> str:\n\
    \        return to_str(value)\n\
     def main()->unit:\n\
    \    print(render(1.5))";
  expect_error "trait rejects concrete type conflict" "E_TYPE_MISMATCH"
    "trait Render:\n\
    \    def render(left: Self, right: Self) -> bool\n\
     impl Render for int:\n\
    \    def render(left: int, right: int) -> bool:\n\
    \        return left == right\n\
     def main()->unit:\n\
    \    print(render(1, \"x\"))";
  expect_error "trait rejects type argument conflict" "E_TYPE_MISMATCH"
    "trait Render:\n\
    \    def render(left: Self, right: Self) -> bool\n\
     impl Render for int:\n\
    \    def render(left: int, right: int) -> bool:\n\
    \        return left == right\n\
     def main()->unit:\n\
    \    print(render(1, \"x\"))";
  expect_error "trait rejects caller missing bound" "E_TYPE_CONSTRAINT"
    "trait Render:\n\
    \    def render(value: Self) -> str\n\
     def caller[T](value: T) -> str:\n\
    \    return render(value)";
  expect_error "trait rejects caller wrong bound" "E_TYPE_CONSTRAINT"
    "trait Render:\n\
    \    def render(value: Self) -> str\n\
     def caller[T](value: T) -> str where T: Eq:\n\
    \    return render(value)";
  expect_error "trait rejects unknown type parameter" "E_TYPE_CONSTRAINT"
    "trait Render:\n\
    \    def render(value: Self) -> str\n\
     def id[T](a: T) -> T where U: Render:\n\
    \    return a";
  expect_error "trait rejects unknown type constraint" "E_TYPE_CONSTRAINT"
    "def id[T](a: T) -> T where T: Nope:\n    return a";
  expect_error "trait rejects duplicate type parameter" "E_TYPE_PARAM"
    "trait Render:\n\
    \    def render(value: Self) -> str\n\
     def id[T, T](a: T) -> T where T: Render:\n\
    \    return a";
  expect_error "trait rejects duplicate constraint" "E_TYPE_CONSTRAINT"
    "trait Render:\n\
    \    def render(value: Self) -> str\n\
     def id[T](a: T) -> T where T: Render, T: Render:\n\
    \    return a";
  expect_error "trait rejects arity conflict" "E_TYPE_ARITY"
    "trait Render:\n\
    \    def render(value: Self) -> str\n\
     def id[T](a: T) -> T where T: Render:\n\
    \    return render(a, a)";
  expect_error "trait rejects invalid impl target" "E_TRAIT_IMPL_TARGET"
    "trait Render:\n\
    \    def render(value: Self) -> str\n\
     impl Render for int -> int:\n\
    \    def render(value: int -> int) -> str:\n\
    \        return to_str(value)";
  expect_error "trait rejects unknown trait impl" "E_TRAIT_UNKNOWN"
    "impl Nope for int:\n\
    \    def render(value: int) -> str:\n\
    \        return to_str(value)";
  expect_error "trait rejects unknown method impl" "E_TRAIT_METHOD"
    "trait Render:\n\
    \    def render(value: Self) -> str\n\
     impl Render for int:\n\
    \    def nope(value: int) -> str:\n\
    \        return to_str(value)\n\
    \    def render(value: int) -> str:\n\
    \        return to_str(value)";
  expect_error "trait rejects missing method impl" "E_TRAIT_METHOD_MISSING"
    "trait Render:\n\
    \    def render(value: Self) -> str\n\
    \    def label(value: Self) -> str\n\
     impl Render for int:\n\
    \    def render(value: int) -> str:\n\
    \        return to_str(value)";
  expect_error "trait rejects duplicate impl" "E_TRAIT_IMPL_DUPLICATE"
    "trait Render:\n\
    \    def render(value: Self) -> str\n\
     impl Render for int:\n\
    \    def render(value: int) -> str:\n\
    \        return to_str(value)\n\
     impl Render for int:\n\
    \    def render(value: int) -> str:\n\
    \        return to_str(value)";
  expect_error "trait rejects impl param mismatch" "E_TRAIT_IMPL_MISMATCH"
    "trait Render:\n\
    \    def render(value: Self) -> int\n\
     impl Render for int:\n\
    \    def render(value: str) -> int:\n\
    \        return 1";
  expect_error "trait rejects impl return mismatch" "E_TRAIT_IMPL_MISMATCH"
    "trait Render:\n\
    \    def render(value: Self) -> str\n\
     impl Render for int:\n\
    \    def render(value: int) -> int:\n\
    \        return value";
  expect_error "trait rejects impl arity mismatch" "E_TYPE_ARITY"
    "trait Render:\n\
    \    def render(value: Self) -> str\n\
     impl Render for int:\n\
    \    def render(value: int, extra: int) -> str:\n\
    \        return to_str(value)";
  expect_error "trait rejects ambiguous method" "E_TRAIT_METHOD_AMBIGUOUS"
    "trait Render:\n\
    \    def render(value: Self) -> str\n\
     impl Render for int:\n\
    \    def render(value: int) -> str:\n\
    \        return to_str(value)\n\
     trait Showable:\n\
    \    def render(value: Self) -> str\n\
     impl Showable for int:\n\
    \    def render(value: int) -> str:\n\
    \        return to_str(value)\n\
     def main()->unit:\n\
    \    print(render(1))";
  match
    Pia.contract_source ~source_name:"test.pia"
      ~contents:
        {pia|
#[expose: Render, render_it]
trait Render:
    def render(value: Self) -> str

impl Render for int:
    def render(value: int) -> str:
        return to_str(value)

def render_it[T](value: T) -> str where T: Render:
    return render(value)
|pia}
      ~options:Pia.Driver.default_options ()
  with
  | Ok rendered -> (
      check "trait contract type_param_constraints"
        (string_contains rendered
           "\"name\":\"T\",\"constraints\":[\"test::Render\"]");
      check "trait contract type_params"
        (string_contains rendered "\"type_params\":[\"T\"]");
      check "trait contract kind + methods + implementations"
        (string_contains rendered "\"kind\":\"trait\""
        && string_contains rendered "\"name\":\"Render\""
        && string_contains rendered "\"type_signature\":\"(Self) -> str\""
        && string_contains rendered "\"implementations\":[\"int\"]");
      match
        Pia.contract_source ~source_name:"test.pia"
          ~contents:
            {pia|
#[expose: Render, render_it]
trait Render:
    def render(value: Self) -> str

impl Render for int:
    def render(value: int) -> str:
        return to_str(value)

def render_it[T](value: T) -> str where T: Render:
    return render(value)
|pia}
          ~options:Pia.Driver.default_options ()
      with
      | Ok again -> check "trait contract reproducible" (again = rendered)
      | Error diagnostics ->
          check "trait contract reproducible" false;
          prerr_endline (Diagnostic.render_all diagnostics))
  | Error diagnostics ->
      check "trait contract type_param_constraints" false;
      prerr_endline (Diagnostic.render_all diagnostics)

let test_user_defined_trait_c_backend () =
  let directory = Filename.temp_file "pia-trait" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "trait.pia" in
  let source =
    {pia|
record Pair:
    value: int

trait Render:
    def render(value: Self) -> str

impl Render for int:
    def render(value: int) -> str:
        return to_str(value)

impl Render for Pair:
    def render(value: Pair) -> str:
        return to_str(value.value)

def render_it[T](value: T) -> str where T: Render:
    return render(value)

def main() -> unit:
    print(render_it(1))
    print(render_it(Pair(1)))
    print(render(1))
    print(render(Pair(1)))
|pia}
  in
  match
    Pia.build_source ~source_name ~contents:source
      ~options:Pia.Driver.default_options ()
  with
  | Error diagnostics ->
      check "trait C backend builds" false;
      prerr_endline (Diagnostic.render_all diagnostics)
  | Ok artifact ->
      let log_path = artifact ^ ".test.log" in
      let status =
        Sys.command
          (Filename.quote artifact ^ " > " ^ Filename.quote log_path ^ " 2>&1")
      in
      let output =
        let channel = open_in_bin log_path in
        Fun.protect
          ~finally:(fun () -> close_in_noerr channel)
          (fun () -> really_input_string channel (in_channel_length channel))
      in
      check "trait C backend builds" true;
      check "trait C backend runs" (status = 0);
      check_string "trait C backend output"
        (String.concat "\n" [ "1"; "1"; "1"; "1"; "" ])
        output;
      if status <> 0 then prerr_endline output

let test_container_trait_type_arguments () =
  check_ok
    "checked trait type params impl type args inference propagation conflicts"
    {pia|
trait Container[T]:
    def first(value: Self) -> T

impl Container[int] for list[int]:
    def first(value: list[int]) -> int:
        return 1

impl Container[str] for list[str]:
    def first(value: list[str]) -> str:
        return "x"

def first_int[X](input: X) -> int where X: Container[int]:
    return first(input)

def first_str[X](input: X) -> str where X: Container[str]:
    return first(input)

def first_it[X, T](input: X) -> T where X: Container[T]:
    return first(input)

def caller[X](input: X) -> int where X: Container[int]:
    return first_int(input)

def main() -> unit:
    print(first([1]))
    print(first(["x"]))
    print(first_int([1]))
    print(first_str(["x"]))
    print(first_int([1]))
    print(first_str(["x"]))
    print(caller([1]))
|pia};
  check_ok "trait type args permit matching checked type args"
    "trait Container[T]:\n\
    \    def first(value: Self) -> T\n\
     impl Container[int] for list[int]:\n\
    \    def first(value: list[int]) -> int:\n\
    \        return 1";
  expect_error "trait rejects concrete type argument mismatch"
    "E_TYPE_CONSTRAINT"
    "trait Container[T]:\n\
    \    def first(value: Self) -> T\n\
     impl Container[int] for list[int]:\n\
    \    def first(value: list[int]) -> int:\n\
    \        return 1\n\
     def main()->unit:\n\
    \    print(first([\"x\"]))";
  expect_error "trait rejects concrete type argument conflict" "E_TYPE_MISMATCH"
    "trait Container[T]:\n\
    \    def first(value: Self) -> T\n\
     impl Container[int] for list[int]:\n\
    \    def first(value: list[int]) -> int:\n\
    \        return 1\n\
     def main()->unit:\n\
    \    print(first([1, \"x\"]))";
  expect_error "trait rejects where type argument mismatch" "E_TYPE_CONSTRAINT"
    "trait Container[T]:\n\
    \    def first(value: Self) -> T\n\
     impl Container[int] for list[int]:\n\
    \    def first(value: list[int]) -> int:\n\
    \        return 1\n\
     def first_int[X](input: X) -> int where X: Container[int]:\n\
    \    return first(input)\n\
     def main()->unit:\n\
    \    print(first_int([\"x\"]))";
  expect_error "trait rejects where type argument conflict" "E_TYPE_MISMATCH"
    "trait Container[T]:\n\
    \    def first(value: Self) -> T\n\
     impl Container[int] for list[int]:\n\
    \    def first(value: list[int]) -> int:\n\
    \        return 1\n\
     def first_int[X](input: X) -> int where X: Container[int]:\n\
    \    return first(input)\n\
     def main()->unit:\n\
    \    print(first_int([1, \"x\"]))";
  expect_error "trait rejects wrong where type argument" "E_TYPE_CONSTRAINT"
    "trait Container[T]:\n\
    \    def first(value: Self) -> T\n\
     impl Container[int] for list[int]:\n\
    \    def first(value: list[int]) -> int:\n\
    \        return 1\n\
     def first_str[X](input: X) -> str where X: Container[str]:\n\
    \    return first(input)\n\
     def main()->unit:\n\
    \    print(first_str([1]))";
  expect_error "trait rejects unknown where type argument" "E_TYPE_UNKNOWN"
    "trait Container[T]:\n\
    \    def first(value: Self) -> T\n\
     def first_int[X](input: X) -> int where X: Container[Nope]:\n\
    \    return 1";
  expect_error "trait rejects where type argument arity" "E_TYPE_ARITY"
    "trait Container[T]:\n\
    \    def first(value: Self) -> T\n\
     def first_int[X](input: X) -> int where X: Container[int, str]:\n\
    \    return 1";
  expect_error "trait rejects missing where type argument" "E_TYPE_ARITY"
    "trait Container[T]:\n\
    \    def first(value: Self) -> T\n\
     def first_int[X](input: X) -> int where X: Container:\n\
    \    return 1";
  expect_error "trait rejects impl type argument arity" "E_TYPE_ARITY"
    "trait Container[T]:\n\
    \    def first(value: Self) -> T\n\
     impl Container[int, str] for list[int]:\n\
    \    def first(value: list[int]) -> int:\n\
    \        return 1";
  expect_error "trait rejects impl type argument unknown" "E_TYPE_UNKNOWN"
    "trait Container[T]:\n\
    \    def first(value: Self) -> T\n\
     impl Container[Nope] for list[int]:\n\
    \    def first(value: list[int]) -> int:\n\
    \        return 1";
  expect_error "trait rejects impl type argument mismatch"
    "E_TRAIT_IMPL_MISMATCH"
    "trait Container[T]:\n\
    \    def first(value: Self) -> T\n\
     impl Container[str] for list[int]:\n\
    \    def first(value: list[int]) -> int:\n\
    \        return 1";
  expect_error "trait rejects impl return type argument mismatch"
    "E_TRAIT_IMPL_MISMATCH"
    "trait Container[T]:\n\
    \    def first(value: Self) -> T\n\
     impl Container[int] for list[int]:\n\
    \    def first(value: list[int]) -> str:\n\
    \        return \"x\"";
  expect_error "trait rejects duplicate trait type parameter" "E_TYPE_PARAM"
    "trait Container[T, T]:\n    def first(value: Self) -> T";
  expect_error "trait rejects duplicate impl type instantiation"
    "E_TRAIT_IMPL_DUPLICATE"
    "trait Container[T]:\n\
    \    def first(value: Self) -> T\n\
     impl Container[int] for list[int]:\n\
    \    def first(value: list[int]) -> int:\n\
    \        return 1\n\
     impl Container[int] for list[int]:\n\
    \    def first(value: list[int]) -> int:\n\
    \        return 1";
  match
    Pia.contract_source ~source_name:"test.pia"
      ~contents:
        {pia|
#[expose: Container, first_int, first_it]
trait Container[T]:
    def first(value: Self) -> T

impl Container[int] for list[int]:
    def first(value: list[int]) -> int:
        return 1

def first_int[X](input: X) -> int where X: Container[int]:
    return first(input)

def first_it[X, T](input: X) -> T where X: Container[T]:
    return first(input)
|pia}
      ~options:Pia.Driver.default_options ()
  with
  | Ok rendered -> (
      check "container contract kind"
        (string_contains rendered "\"kind\":\"trait\"");
      check "container contract rendered checked type argument"
        (string_contains rendered
           "\"name\":\"X\",\"constraints\":[\"test::Container[int]\"]");
      check "container contract type param propagation"
        (string_contains rendered
           "\"name\":\"X\",\"constraints\":[\"test::Container[T]\"]");
      check "container contract trait type_params"
        (string_contains rendered "\"name\":\"Container\""
        && string_contains rendered "\"type_params\":[\"T\"]");
      check "container contract impl target"
        (string_contains rendered "\"implementations\":[\"list[int]\"]");
      match
        Pia.contract_source ~source_name:"test.pia"
          ~contents:
            {pia|
#[expose: Container, first_int, first_it]
trait Container[T]:
    def first(value: Self) -> T

impl Container[int] for list[int]:
    def first(value: list[int]) -> int:
        return 1

def first_int[X](input: X) -> int where X: Container[int]:
    return first(input)

def first_it[X, T](input: X) -> T where X: Container[T]:
    return first(input)
|pia}
          ~options:Pia.Driver.default_options ()
      with
      | Ok again -> check "container contract reproducible" (again = rendered)
      | Error diagnostics ->
          check "container contract reproducible" false;
          prerr_endline (Diagnostic.render_all diagnostics))
  | Error diagnostics ->
      check "container contract checked type args" false;
      prerr_endline (Diagnostic.render_all diagnostics)

let test_container_trait_c_backend () =
  let directory = Filename.temp_file "pia-container" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "container.pia" in
  let source =
    {pia|
trait Container[T]:
    def first(value: Self) -> T

impl Container[int] for list[int]:
    def first(value: list[int]) -> int:
        return 1

impl Container[str] for list[str]:
    def first(value: list[str]) -> str:
        return "x"

def first_int[X](input: X) -> int where X: Container[int]:
    return first(input)

def first_str[X](input: X) -> str where X: Container[str]:
    return first(input)

def main() -> unit:
    print(first_int([1]))
    print(first_str(["x"]))
    print(first([1]))
    print(first(["x"]))
|pia}
  in
  match
    Pia.build_source ~source_name ~contents:source
      ~options:Pia.Driver.default_options ()
  with
  | Error diagnostics ->
      check "container C backend builds" false;
      prerr_endline (Diagnostic.render_all diagnostics)
  | Ok artifact ->
      let log_path = artifact ^ ".test.log" in
      let status =
        Sys.command
          (Filename.quote artifact ^ " > " ^ Filename.quote log_path ^ " 2>&1")
      in
      let output =
        let channel = open_in_bin log_path in
        Fun.protect
          ~finally:(fun () -> close_in_noerr channel)
          (fun () -> really_input_string channel (in_channel_length channel))
      in
      check "container C backend builds" true;
      check "container C backend runs" (status = 0);
      check_string "container C backend output"
        (String.concat "\n" [ "1"; "x"; "1"; "x"; "" ])
        output;
      if status <> 0 then prerr_endline output

let test_checked_kind_runtime_dictionaries () =
  let directory = Filename.temp_file "pia-checked-kind-dict" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "checked-kind-dict.pia" in
  let source =
    {pia|
record Pair:
    value: int

enum Choice:
    Empty
    One(int)

def ordered[T: Ordered](a: T, b: T) -> bool:
    return a < b

def eq[T: Eq](a: T, b: T) -> bool:
    return a == b

def num[T: Num](a: T, b: T) -> T:
    return a + b - a * b + a / b

def num_neg[T: Num](value: T) -> T:
    return -value

def show[T: Show](value: T) -> str:
    return to_str(value)

def cloned[T: Clone](value: T) -> T:
    return clone(value)

def ordered_caller[T: Ordered](a: T, b: T) -> bool:
    let f = ordered
    let g = f
    return g(a, b)

def eq_shadowed[T: Eq](a: T, b: T) -> bool:
    let f = eq
    if true:
        let f = 1
        print(f)
    return f(a, b)

def show_alias[T: Show](value: T) -> str:
    let f = show
    let g = f
    return g(value)

def cloned_alias[T: Clone](value: T) -> T:
    let f = cloned
    return f(value)

def num_alias[T: Num](a: T, b: T) -> T:
    let f = num
    return f(a, b)

def main() -> unit:
    print(ordered(1, 2))
    print(ordered(1.5, 2.5))
    print(ordered("a", "b"))
    print(ordered(b"a", b"b"))
    print(ordered_caller(1, 2))
    print(ordered_caller("a", "b"))
    print(eq(unit, unit))
    print(eq(true, true))
    print(eq(1, 1))
    print(eq(1.5, 1.5))
    print(eq("x", "x"))
    print(eq(b"x", b"x"))
    print(eq([1], [1]))
    print(eq((1, "x"), (1, "x")))
    print(eq(Some(1), Some(1)))
    print(eq(Ok(1), Ok(1)))
    print(eq(Err("x"), Err("x")))
    print(eq(Pair(1), Pair(1)))
    print(eq(Empty, Empty))
    print(eq(One(1), One(1)))
    print(eq_shadowed(1, 1))
    print(eq_shadowed("x", "x"))
    print(num(1, 2))
    print(num(1.5, 2.5))
    print(num_alias(1, 2))
    print(num_alias(1.5, 2.5))
    print(num_neg(1))
    print(num_neg(1.5))
    print(show(unit))
    print(show(true))
    print(show(1))
    print(show(1.5))
    print(show("x"))
    print(show(b"x"))
    print(show([1]))
    print(show((1, "x")))
    print(show(Some(1)))
    print(show(Ok(1)))
    print(show(Err("x")))
    print(show(Pair(1)))
    print(show(Empty))
    print(show(One(1)))
    print(show_alias(1))
    print(show_alias(1.5))
    print(cloned(unit))
    print(cloned(1))
    print(cloned(1.5))
    print(cloned("x"))
    print(cloned(b"x"))
    print(cloned([1]))
    print(cloned((1, "x")))
    print(cloned(Some(1)))
    print(cloned(Ok(1)))
    print(cloned(Err("x")))
    print(cloned(Pair(1)))
    print(cloned(Empty))
    print(cloned(One(1)))
    print(cloned_alias(1))
    print(cloned_alias("x"))
|pia}
  in
  match
    Pia.build_source ~source_name ~contents:source
      ~options:Pia.Driver.default_options ()
  with
  | Error diagnostics ->
      check "checked kind runtime dictionary C backend builds" false;
      prerr_endline (Diagnostic.render_all diagnostics)
  | Ok artifact ->
      let log_path = artifact ^ ".test.log" in
      let status =
        Sys.command
          (Filename.quote artifact ^ " > " ^ Filename.quote log_path ^ " 2>&1")
      in
      let output =
        let channel = open_in_bin log_path in
        Fun.protect
          ~finally:(fun () -> close_in_noerr channel)
          (fun () -> really_input_string channel (in_channel_length channel))
      in
      check "checked kind runtime dictionary C backend builds" true;
      check "checked kind runtime dictionary C backend runs" (status = 0);
      let generated_c =
        let generated_c_path = artifact ^ ".c" in
        let channel = open_in_bin generated_c_path in
        Fun.protect
          ~finally:(fun () -> close_in_noerr channel)
          (fun () -> really_input_string channel (in_channel_length channel))
      in
      check "checked kind generated concrete keyed Ordered int"
        (string_contains generated_c
           "__trait_dispatch_Ordered_less_concrete_int");
      check "checked kind shared Ordered dictionary"
        (string_contains generated_c "__pia_dict_T_Ordered"
        || string_contains generated_c "__pia_dict_X_Ordered");
      check "checked kind no per-operation dictionary keys"
        ((not (string_contains generated_c "__pia_dict_T_Ordered_less"))
        && not (string_contains generated_c "__pia_dict_T_Ordered_less_equal"));
      check "checked kind shared Eq dictionary"
        (string_contains generated_c "__pia_dict_T_Eq"
        || string_contains generated_c "__pia_dict_X_Eq");
      check "checked kind shared Num dictionary"
        (string_contains generated_c "__pia_dict_T_Num"
        || string_contains generated_c "__pia_dict_X_Num");
      check "checked kind shared Show dictionary"
        (string_contains generated_c "__pia_dict_T_Show"
        || string_contains generated_c "__pia_dict_X_Show");
      check "checked kind shared Clone dictionary"
        (string_contains generated_c "__pia_dict_T_Clone"
        || string_contains generated_c "__pia_dict_X_Clone");
      check "checked kind generated concrete keyed Ordered float"
        (string_contains generated_c
           "__trait_dispatch_Ordered_less_concrete_float");
      check "checked kind generated concrete keyed Ordered str"
        (string_contains generated_c
           "__trait_dispatch_Ordered_less_concrete_str");
      check "checked kind generated concrete keyed Ordered bytes"
        (string_contains generated_c
           "__trait_dispatch_Ordered_less_concrete_bytes");
      check "checked kind generated concrete keyed Eq unit"
        (string_contains generated_c "__trait_dispatch_Eq_equal_concrete_unit");
      check "checked kind generated concrete keyed Eq bool"
        (string_contains generated_c "__trait_dispatch_Eq_equal_concrete_bool");
      check "checked kind generated concrete keyed Eq list[int]"
        (string_contains generated_c
           "__trait_dispatch_Eq_equal_concrete_list_int_");
      check "checked kind generated matching key list[int]"
        (string_contains generated_c
           "pia_dictionary_key_is(pia_dict_key, \"list[int]\")");
      check "checked kind generated concrete keyed Eq tuple"
        (string_contains generated_c
           "__trait_dispatch_Eq_equal_concrete__int__str_");
      check "checked kind generated matching key rendered tuple"
        (string_contains generated_c
           "pia_dictionary_key_is(pia_dict_key, \"(int, str)\")");
      check "checked kind generated concrete keyed Eq option"
        (string_contains generated_c
           "__trait_dispatch_Eq_equal_concrete_option_int_");
      check "checked kind generated concrete keyed Eq result"
        (string_contains generated_c
           "__trait_dispatch_Eq_equal_concrete_result_int____");
      check "checked kind generated concrete keyed Eq record"
        (string_contains generated_c "::Pair");
      check "checked kind generated concrete keyed Eq enum"
        (string_contains generated_c "::Choice");
      check "checked kind generated concrete keyed Num int"
        (string_contains generated_c "__trait_dispatch_Num_add_concrete_int");
      check "checked kind generated concrete keyed Num float"
        (string_contains generated_c "__trait_dispatch_Num_add_concrete_float");
      check "checked kind generated concrete keyed Show list[int]"
        (string_contains generated_c
           "__trait_dispatch_Show_to_str_concrete_list_int_");
      check "checked kind generated concrete keyed Clone list[int]"
        (string_contains generated_c
           "__trait_dispatch_Clone_clone_concrete_list_int_");
      check "checked kind generated no checked trait implementation"
        (string_contains generated_c "no checked trait implementation");
      check "checked kind generated no universal key fallback"
        (not
           (string_contains generated_c
              "if (pia_dict_key.tag == P_STR && pia_dict_key.data != NULL) \
               return pia_bool(pia_compare(a0, a1) < 0);"));
      check_string "checked kind runtime dictionary C backend output"
        (String.concat "\n"
           [
             "true";
             "true";
             "true";
             "true";
             "true";
             "true";
             "true";
             "true";
             "true";
             "true";
             "true";
             "true";
             "true";
             "true";
             "true";
             "true";
             "true";
             "true";
             "true";
             "true";
             "1";
             "true";
             "1";
             "true";
             "1";
             "0.85";
             "1";
             "0.85";
             "-1";
             "-1.5";
             "unit";
             "true";
             "1";
             "1.5";
             "x";
             "x";
             "[1]";
             "(1, x)";
             "Some(1)";
             "Ok(1)";
             "Err(x)";
             "Pair(value=1)";
             "Empty";
             "One(1)";
             "1";
             "1.5";
             "unit";
             "1";
             "1.5";
             "x";
             "x";
             "[1]";
             "(1, x)";
             "Some(1)";
             "Ok(1)";
             "Err(x)";
             "Pair(value=1)";
             "Empty";
             "One(1)";
             "1";
             "x";
             "";
           ])
        output;
      if status <> 0 then prerr_endline output

let test_checked_associated_types () =
  check_ok
    "associated types registration Self propagation inference valid matching"
    {pia|
trait Container[T]:
    type Item
    def first(value: Self) -> Self::Item
    def replace(value: Self, replacement: Self::Item) -> Self::Item

impl Container[int] for list[int]:
    type Item = int
    def first(value: list[int]) -> int:
        return 1

    def replace(value: list[int], replacement: int) -> int:
        return replacement

impl Container[str] for list[str]:
    type Item = str
    def first(value: list[str]) -> str:
        return "x"

    def replace(value: list[str], replacement: str) -> str:
        return replacement

def first_item[X](input: X) -> X::Item where X: Container[int]:
    return first(input)

def first_it[X](input: X) -> X::Item where X: Container[int]:
    return replace(input, first(input))

def caller[X](input: X) -> X::Item where X: Container[int]:
    return first_item(input)

def main() -> unit:
    print(first([1]))
    print(first(["x"]))
    print(replace([1], 2))
    print(replace(["x"], "y"))
    print(first_item([1]))
    print(first_it([1]))
    print(caller([1]))
|pia};
  expect_error "associated rejects unknown projection type" "E_TYPE_UNKNOWN"
    "trait Container[T]:\n\
    \    type Item\n\
    \    def first(value: Self) -> Self::Item\n\
     def f[X](value: X) -> X::Nope where X: Container[int]:\n\
    \    return value";
  expect_error "associated rejects projection on unconstrained type"
    "E_TYPE_UNKNOWN" "def f[X](value: X) -> X::Item:\n    return value";
  expect_error "associated rejects projection on wrong trait" "E_TYPE_UNKNOWN"
    "trait Container[T]:\n\
    \    type Item\n\
    \    def first(value: Self) -> Self::Item\n\
     trait Render:\n\
    \    def render(value: Self) -> str\n\
     def f[X](value: X) -> X::Item where X: Render:\n\
    \    return value";
  expect_error "associated rejects Self projection on unknown associated"
    "E_TYPE_UNKNOWN"
    "trait Container[T]:\n    def first(value: Self) -> Self::Item";
  expect_error "associated rejects concrete type argument conflict"
    "E_TYPE_MISMATCH"
    "trait Container[T]:\n\
    \    type Item\n\
    \    def first(value: Self) -> Self::Item\n\
     impl Container[int] for list[int]:\n\
    \    type Item = int\n\
    \    def first(value: list[int]) -> int:\n\
    \        return 1\n\
     def first_item[X](input: X) -> X::Item where X: Container[int]:\n\
    \    return first(input)\n\
     def main()->unit:\n\
    \    print(first_item([1, \"x\"]))";
  expect_error "associated rejects return type conflict" "E_TYPE_MISMATCH"
    "trait Container[T]:\n\
    \    type Item\n\
    \    def first(value: Self) -> Self::Item\n\
     impl Container[int] for list[int]:\n\
    \    type Item = int\n\
    \    def first(value: list[int]) -> int:\n\
    \        return 1\n\
     def first_item[X](input: X) -> X::Item where X: Container[int]:\n\
    \    return \"x\"";
  expect_error "associated rejects impl type conflict" "E_TRAIT_IMPL_MISMATCH"
    "trait Container[T]:\n\
    \    type Item\n\
    \    def first(value: Self) -> Self::Item\n\
     impl Container[int] for list[int]:\n\
    \    type Item = int\n\
    \    def first(value: list[int]) -> str:\n\
    \        return \"x\"";
  expect_error "associated rejects impl type mismatch" "E_TRAIT_IMPL_MISMATCH"
    "trait Container[T]:\n\
    \    type Item\n\
    \    def first(value: Self) -> Self::Item\n\
     impl Container[int] for list[int]:\n\
    \    type Item = str\n\
    \    def first(value: list[int]) -> int:\n\
    \        return 1";
  expect_error "associated rejects impl unknown associated"
    "E_TRAIT_ASSOC_UNKNOWN"
    "trait Container[T]:\n\
    \    type Item\n\
    \    def first(value: Self) -> Self::Item\n\
     impl Container[int] for list[int]:\n\
    \    type Item = int\n\
    \    type Nope = int\n\
    \    def first(value: list[int]) -> int:\n\
    \        return 1";
  expect_error "associated rejects impl missing associated"
    "E_TRAIT_ASSOC_MISSING"
    "trait Container[T]:\n\
    \    type Item\n\
    \    def first(value: Self) -> Self::Item\n\
     impl Container[int] for list[int]:\n\
    \    def first(value: list[int]) -> int:\n\
    \        return 1";
  expect_error "associated rejects impl duplicate associated"
    "E_TRAIT_ASSOC_DUPLICATE"
    "trait Container[T]:\n\
    \    type Item\n\
    \    def first(value: Self) -> Self::Item\n\
     impl Container[int] for list[int]:\n\
    \    type Item = int\n\
    \    type Item = int\n\
    \    def first(value: list[int]) -> int:\n\
    \        return 1";
  expect_error "associated rejects trait duplicate associated" "E_TYPE_PARAM"
    "trait Container[T]:\n\
    \    type Item\n\
    \    type Item\n\
    \    def first(value: Self) -> Self::Item";
  expect_error "associated rejects trait type param conflict" "E_TYPE_PARAM"
    "trait Container[Item]:\n\
    \    type Item\n\
    \    def first(value: Self) -> Self::Item";
  match
    Pia.contract_source ~source_name:"test.pia"
      ~contents:
        {pia|
#[expose: Container, first_item]
trait Container[T]:
    type Item
    def first(value: Self) -> Self::Item

impl Container[int] for list[int]:
    type Item = int
    def first(value: list[int]) -> int:
        return 1

def first_item[X](input: X) -> X::Item where X: Container[int]:
    return first(input)
|pia}
      ~options:Pia.Driver.default_options ()
  with
  | Ok rendered -> (
      check "associated contract Self projection"
        (string_contains rendered "\"type_signature\":\"(Self) -> Self::Item\"");
      check "associated contract X projection"
        (string_contains rendered "\"type_signature\":\"(X) -> X::Item\"");
      match
        Pia.contract_source ~source_name:"test.pia"
          ~contents:
            {pia|
#[expose: Container, first_item]
trait Container[T]:
    type Item
    def first(value: Self) -> Self::Item

impl Container[int] for list[int]:
    type Item = int
    def first(value: list[int]) -> int:
        return 1

def first_item[X](input: X) -> X::Item where X: Container[int]:
    return first(input)
|pia}
          ~options:Pia.Driver.default_options ()
      with
      | Ok again -> check "associated contract reproducible" (again = rendered)
      | Error diagnostics ->
          check "associated contract reproducible" false;
          prerr_endline (Diagnostic.render_all diagnostics))
  | Error diagnostics ->
      check "associated contract projections" false;
      prerr_endline (Diagnostic.render_all diagnostics)

let test_checked_associated_types_c_backend () =
  let directory = Filename.temp_file "pia-associated" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "associated.pia" in
  let source =
    {pia|
trait Container[T]:
    type Item
    def first(value: Self) -> Self::Item

impl Container[int] for list[int]:
    type Item = int
    def first(value: list[int]) -> int:
        return 1

impl Container[str] for list[str]:
    type Item = str
    def first(value: list[str]) -> str:
        return "x"

def first_item[X](input: X) -> X::Item where X: Container[int]:
    return first(input)

def main() -> unit:
    print(first_item([1]))
    print(first([1]))
    print(first(["x"]))
|pia}
  in
  match
    Pia.build_source ~source_name ~contents:source
      ~options:Pia.Driver.default_options ()
  with
  | Error diagnostics ->
      check "associated C backend builds" false;
      prerr_endline (Diagnostic.render_all diagnostics)
  | Ok artifact ->
      let log_path = artifact ^ ".test.log" in
      let status =
        Sys.command
          (Filename.quote artifact ^ " > " ^ Filename.quote log_path ^ " 2>&1")
      in
      let output =
        let channel = open_in_bin log_path in
        Fun.protect
          ~finally:(fun () -> close_in_noerr channel)
          (fun () -> really_input_string channel (in_channel_length channel))
      in
      check "associated C backend builds" true;
      check "associated C backend runs" (status = 0);
      check_string "associated C backend output"
        (String.concat "\n" [ "1"; "1"; "x"; "" ])
        output;
      if status <> 0 then prerr_endline output

let test_checked_associated_types_runtime_dictionaries () =
  let directory = Filename.temp_file "pia-associated-dict" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "associated-dict.pia" in
  let source =
    {pia|
trait Container[T]:
    type Item
    def first(value: Self) -> Self::Item

impl Container[int] for list[int]:
    type Item = int
    def first(value: list[int]) -> int:
        return 1

impl Container[str] for list[str]:
    type Item = str
    def first(value: list[str]) -> str:
        return "x"

def typed_arg[X, T](input: X) -> X::Item where X: Container[T]:
    return first(input)

def caller[X, T](input: X) -> X::Item where X: Container[T]:
    let f = typed_arg
    let g = f
    return g(input)

def main() -> unit:
    print(caller([1]))
    print(caller(["x"]))
|pia}
  in
  match
    Pia.build_source ~source_name ~contents:source
      ~options:Pia.Driver.default_options ()
  with
  | Error diagnostics ->
      check "runtime dictionary C backend builds" false;
      prerr_endline (Diagnostic.render_all diagnostics)
  | Ok artifact ->
      let log_path = artifact ^ ".test.log" in
      let status =
        Sys.command
          (Filename.quote artifact ^ " > " ^ Filename.quote log_path ^ " 2>&1")
      in
      let output =
        let channel = open_in_bin log_path in
        Fun.protect
          ~finally:(fun () -> close_in_noerr channel)
          (fun () -> really_input_string channel (in_channel_length channel))
      in
      check "runtime dictionary C backend builds" true;
      check "runtime dictionary C backend runs" (status = 0);
      check_string "runtime dictionary C backend output"
        (String.concat "\n" [ "1"; "x"; "" ])
        output;
      let generated_c =
        let generated_c_path = artifact ^ ".c" in
        let channel = open_in_bin generated_c_path in
        Fun.protect
          ~finally:(fun () -> close_in_noerr channel)
          (fun () -> really_input_string channel (in_channel_length channel))
      in
      let runtime_text =
        let candidates =
          [
            "runtime/pia_runtime.h";
            "runtime/pia_runtime.c";
            "../../../runtime/pia_runtime.h";
            "../../../runtime/pia_runtime.c";
          ]
        in
        String.concat "\n"
          (List.filter_map
             (fun path ->
               if Sys.file_exists path then
                 let channel = open_in_bin path in
                 Some
                   (Fun.protect
                      ~finally:(fun () -> close_in_noerr channel)
                      (fun () ->
                        really_input_string channel (in_channel_length channel)))
               else None)
             candidates)
      in
      let generated_and_runtime = generated_c ^ runtime_text in
      check "PiaDict dictionary records"
        (string_contains generated_and_runtime "typedef struct PiaDict PiaDict;"
        && string_contains generated_and_runtime "struct PiaDict {");
      check "PiaDict key + rendered type args"
        (string_contains generated_and_runtime "char *key;"
        && string_contains generated_and_runtime "char *rendered_type_args;");
      check "PiaDict concrete dispatch targets"
        (string_contains generated_and_runtime
           "char **concrete_dispatch_targets;"
        && string_contains generated_and_runtime
             "size_t concrete_dispatch_count;");
      check "PiaDict associated type mappings"
        (string_contains generated_and_runtime "char **associated_type_names;"
        && string_contains generated_and_runtime
             "char **associated_type_mappings;");
      check "PiaDict nested dictionaries"
        (string_contains generated_and_runtime "PiaDict **nested;"
        && string_contains generated_and_runtime "size_t nested_count;");
      check "PiaDict concrete dispatch matching keys"
        (string_contains generated_and_runtime "pia_dictionary_has_target"
        && string_contains generated_and_runtime "pia_dictionary_key_is");
      check "PiaDict rendered type args matching key"
        (string_contains generated_and_runtime
           "pia_dictionary_rendered_type_args_is"
        && string_contains generated_and_runtime
             "pia_dictionary_set_rendered_type_args");
      check "PiaDict rendered type args int"
        (string_contains generated_c "\"[int]\"");
      check "PiaDict rendered type args str"
        (string_contains generated_c "\"[str]\"");
      check "PiaDict associated type Item int"
        (string_contains generated_c "pia_dictionary_add_associated_type"
        && string_contains generated_c "\"Item\", \"int\"");
      check "PiaDict associated type Item str"
        (string_contains generated_c "\"Item\", \"str\"");
      check "PiaDict nested Self::Item"
        (string_contains generated_c "pia_dictionary_add_nested"
        && string_contains generated_c "\"Self::Item\"");
      check "PiaDict X::Item caller dispatch"
        (string_contains generated_c "__trait_dispatch_Container__T__first");
      check "shared PiaDict per type param + trait"
        (string_contains generated_c "__pia_dict_X_Container");
      check "no per-method dictionary forwarding"
        ((not (string_contains generated_c "__pia_dict_X_Container_T_first"))
        && not (string_contains generated_c "__pia_dict_X_Container_T_replace")
        );
      check "shared PiaDict concrete dispatch targets"
        (string_contains generated_c "pia_dictionary_add_target");
      check "shared PiaDict concrete target count"
        (string_contains generated_and_runtime "concrete_dispatch_count");
      check "shared PiaDict rendered type args + assoc + nested + key"
        (string_contains generated_and_runtime "rendered_type_args"
        && string_contains generated_and_runtime "associated_type_mappings"
        && string_contains generated_and_runtime "nested");
      if status <> 0 then prerr_endline output

let test_clone_constraint () =
  check_ok
    "Clone type constraint checked cloning per-call inference concrete types \
     caller"
    {pia|
record Pair:
    value: int

enum Choice:
    Empty
    One(int)

def duplicate[T: Clone](value: T) -> T:
    return clone(value)

def duplicate_pair[T: Clone](left: T, right: T) -> T:
    return clone(left)

def caller[T: Clone](value: T) -> T:
    return duplicate(value)

def main() -> unit:
    print(duplicate(unit))
    print(duplicate(true))
    print(duplicate(1))
    print(duplicate(1.5))
    print(duplicate("x"))
    print(duplicate(b"x"))
    print(duplicate([1]))
    print(duplicate((1, "x")))
    print(duplicate(Some(1)))
    print(duplicate(Ok(1)))
    print(duplicate(Err("x")))
    print(duplicate(Pair(1)))
    print(duplicate(Empty))
    print(duplicate(One(1)))
    print(duplicate(1))
    print(duplicate("x"))
    print(duplicate_pair(1, 2))
    print(duplicate_pair("x", "y"))
    print(caller(1))
    print(caller("x"))
|pia};
  expect_error "Clone concrete conflict" "E_TYPE_MISMATCH"
    "def duplicate_pair[T: Clone](left: T, right: T) -> T:\n\
    \    return clone(left)\n\n\
     def main()->unit:\n\
    \    print(duplicate_pair(1, \"x\"))";
  expect_error "Clone concrete type conflict" "E_TYPE_MISMATCH"
    "def duplicate_pair[T: Clone](left: T, right: T) -> T:\n\
    \    return clone(left)\n\n\
     def main()->unit:\n\
    \    print(duplicate_pair(1, \"x\"))";
  expect_error "Clone required for clone on type parameter" "E_TYPE_CONSTRAINT"
    "def duplicate[T](value: T) -> T:\n    return clone(value)";
  expect_error "Clone invalid function" "E_TYPE_CONSTRAINT"
    "def duplicate[T: Clone](value: T) -> T:\n\
    \    return clone(value)\n\n\
     def main()->unit:\n\
    \    let f = fn(a: int): a\n\
    \    print(duplicate(f))";
  expect_error "Clone invalid exception" "E_TYPE_CONSTRAINT"
    "exception E\n\
     def duplicate[T: Clone](value: T) -> T:\n\
    \    return clone(value)\n\n\
     def main()->unit:\n\
    \    let e = E()\n\
    \    print(duplicate(e))";
  expect_error "Clone caller bound required" "E_TYPE_CONSTRAINT"
    "def duplicate[T: Clone](value: T) -> T:\n\
    \    return clone(value)\n\
     def caller[T](value: T) -> T:\n\
    \    return duplicate(value)";
  expect_error "Clone Show does not imply Clone" "E_TYPE_CONSTRAINT"
    "def duplicate[T: Clone](value: T) -> T:\n\
    \    return clone(value)\n\
     def caller[T: Show](value: T) -> T:\n\
    \    return duplicate(value)";
  expect_error "Clone Ordered does not imply Clone" "E_TYPE_CONSTRAINT"
    "def duplicate[T: Clone](value: T) -> T:\n\
    \    return clone(value)\n\
     def caller[T: Ordered](value: T) -> T:\n\
    \    return duplicate(value)";
  expect_error "Clone Eq does not imply Clone" "E_TYPE_CONSTRAINT"
    "def duplicate[T: Clone](value: T) -> T:\n\
    \    return clone(value)\n\
     def caller[T: Eq](value: T) -> T:\n\
    \    return duplicate(value)";
  expect_error "Clone Num does not imply Clone" "E_TYPE_CONSTRAINT"
    "def duplicate[T: Clone](value: T) -> T:\n\
    \    return clone(value)\n\
     def caller[T: Num](value: T) -> T:\n\
    \    return duplicate(value)";
  expect_error "Clone unknown constraint" "E_TYPE_CONSTRAINT"
    "def id[T: Copy](a: T) -> T:\n    return a";
  expect_error "Clone duplicate type parameter" "E_TYPE_PARAM"
    "def id[T: Clone, T](a: T) -> T:\n    return a";
  expect_error "Clone arity rejects extra argument" "E_TYPE_ARITY"
    "def duplicate[T: Clone](value: T) -> T:\n\
    \    return clone(value)\n\n\
     def main()->unit:\n\
    \    print(duplicate(1, 2))";
  let contract_contents =
    {pia|
#[expose: duplicate]
def duplicate[T: Clone](value: T) -> T:
    return clone(value)
|pia}
  in
  let render_contract () =
    Pia.contract_source ~source_name:"test.pia" ~contents:contract_contents
      ~options:Pia.Driver.default_options ()
  in
  match render_contract () with
  | Ok rendered -> (
      check "Clone contract type_param_constraints"
        (string_contains rendered "\"name\":\"T\",\"constraints\":[\"Clone\"]");
      match render_contract () with
      | Ok again -> check "Clone contract reproducible" (again = rendered)
      | Error diagnostics ->
          check "Clone contract reproducible" false;
          prerr_endline (Diagnostic.render_all diagnostics))
  | Error diagnostics ->
      check "Clone contract type_param_constraints" false;
      prerr_endline (Diagnostic.render_all diagnostics)

let test_clone_c_backend () =
  let directory = Filename.temp_file "pia-clone" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "clone.pia" in
  let source =
    {pia|
record Pair:
    value: int

enum Choice:
    Empty
    One(int)

def duplicate[T: Clone](value: T) -> T:
    return clone(value)

def main() -> unit:
    print(duplicate(unit))
    print(duplicate(true))
    print(duplicate(1))
    print(duplicate(1.5))
    print(duplicate("x"))
    print(duplicate(b"x"))
    print(duplicate([1, 2]))
    print(duplicate((1, "x")))
    print(duplicate(Some(1)))
    print(duplicate(Ok(1)))
    print(duplicate(Err("x")))
    print(duplicate(Pair(1)))
    print(duplicate(Empty))
    print(duplicate(One(1)))
    let mut original_list = [1]
    let cloned_list = clone(original_list)
    original_list[0] = 2
    print(cloned_list)
    print(original_list)
    let mut original_record = Pair(1)
    let cloned_record = clone(original_record)
    original_record.value = 2
    print(cloned_record)
    print(original_record)
    let mut inner = [1]
    let mut original_nested = [inner]
    let cloned_nested = clone(original_nested)
    inner[0] = 2
    print(cloned_nested)
    print(original_nested)
|pia}
  in
  match
    Pia.build_source ~source_name ~contents:source
      ~options:Pia.Driver.default_options ()
  with
  | Error diagnostics ->
      check "Clone C backend builds" false;
      prerr_endline (Diagnostic.render_all diagnostics)
  | Ok artifact ->
      let log_path = artifact ^ ".test.log" in
      let status =
        Sys.command
          (Filename.quote artifact ^ " > " ^ Filename.quote log_path ^ " 2>&1")
      in
      let output =
        let channel = open_in_bin log_path in
        Fun.protect
          ~finally:(fun () -> close_in_noerr channel)
          (fun () -> really_input_string channel (in_channel_length channel))
      in
      check "Clone C backend builds" true;
      check "Clone C backend runs" (status = 0);
      check_string "Clone C backend output"
        (String.concat "\n"
           [
             "unit";
             "true";
             "1";
             "1.5";
             "x";
             "x";
             "[1, 2]";
             "(1, x)";
             "Some(1)";
             "Ok(1)";
             "Err(x)";
             "Pair(value=1)";
             "Empty";
             "One(1)";
             "[1]";
             "[2]";
             "Pair(value=1)";
             "Pair(value=2)";
             "[[1]]";
             "[[2]]";
             "";
           ])
        output;
      if status <> 0 then prerr_endline output

let test_show_constraint () =
  check_ok
    "Show type constraint checked to_str per-call inference concrete types \
     caller"
    {pia|
record Pair:
    value: int

enum Choice:
    Empty
    One(int)

def render[T: Show](value: T) -> str:
    return to_str(value)

def render_pair[T: Show](left: T, right: T) -> str:
    return to_str(left) + " " + to_str(right)

def caller[T: Show](value: T) -> str:
    return render(value)

def main() -> unit:
    print(render(unit))
    print(render(true))
    print(render(1))
    print(render(1.5))
    print(render("x"))
    print(render(b"x"))
    print(render([1]))
    print(render((1, "x")))
    print(render(Some(1)))
    print(render(Ok(1)))
    print(render(Err("x")))
    print(render(Pair(1)))
    print(render(Empty))
    print(render(One(1)))
    print(render_pair(1, 2))
    print(render_pair("x", "y"))
    print(caller(1))
    print(caller("x"))
|pia};
  expect_error "Show concrete conflict" "E_TYPE_MISMATCH"
    "def render_pair[T: Show](left: T, right: T) -> str:\n\
    \    return to_str(left) + to_str(right)\n\n\
     def main()->unit:\n\
    \    print(render_pair(1, \"x\"))";
  expect_error "Show concrete type conflict" "E_TYPE_MISMATCH"
    "def render_pair[T: Show](left: T, right: T) -> str:\n\
    \    return to_str(left) + to_str(right)\n\n\
     def main()->unit:\n\
    \    print(render_pair(1, \"x\"))";
  expect_error "Show required for to_str on type parameter" "E_TYPE_CONSTRAINT"
    "def render[T](value: T) -> str:\n    return to_str(value)";
  expect_error "Show invalid function" "E_TYPE_CONSTRAINT"
    "def render[T: Show](value: T) -> str:\n\
    \    return to_str(value)\n\n\
     def main()->unit:\n\
    \    let f = fn(a: int): a\n\
    \    print(render(f))";
  expect_error "Show invalid exception" "E_TYPE_CONSTRAINT"
    "exception E\n\
     def render[T: Show](value: T) -> str:\n\
    \    return to_str(value)\n\n\
     def main()->unit:\n\
    \    let e = E()\n\
    \    print(render(e))";
  expect_error "Show caller bound required" "E_TYPE_CONSTRAINT"
    "def render[T: Show](value: T) -> str:\n\
    \    return to_str(value)\n\
     def caller[T](value: T) -> str:\n\
    \    return render(value)";
  expect_error "Show Ordered does not imply Show" "E_TYPE_CONSTRAINT"
    "def render[T: Show](value: T) -> str:\n\
    \    return to_str(value)\n\
     def caller[T: Ordered](value: T) -> str:\n\
    \    return render(value)";
  expect_error "Show Eq does not imply Show" "E_TYPE_CONSTRAINT"
    "def render[T: Show](value: T) -> str:\n\
    \    return to_str(value)\n\
     def caller[T: Eq](value: T) -> str:\n\
    \    return render(value)";
  expect_error "Show Num does not imply Show" "E_TYPE_CONSTRAINT"
    "def render[T: Show](value: T) -> str:\n\
    \    return to_str(value)\n\
     def caller[T: Num](value: T) -> str:\n\
    \    return render(value)";
  expect_error "Show unknown constraint" "E_TYPE_CONSTRAINT"
    "def id[T: Display](a: T) -> T:\n    return a";
  expect_error "Show duplicate type parameter" "E_TYPE_PARAM"
    "def id[T: Show, T](a: T) -> T:\n    return a";
  let parsed =
    Pia__Parser.parse_source ~file:"test.pia"
      "def id[U](a: U) -> U:\n    return a"
  in
  let (func : Pia__Ast.function_decl) =
    match parsed.items with
    | [ Pia__Ast.Function func ] ->
        { func with type_param_constraints = [ ("T", [ "Show" ]) ] }
    | _ -> failwith "test setup"
  in
  let malformed = { parsed with items = [ Pia__Ast.Function func ] } in
  let rejected =
    try
      Pia__Check_driver.register_functions (Pia__Check.registry ()) "test"
        malformed (Pia__Check.aliases ()) [] false;
      false
    with Pia__Check_error.Check_error error ->
      error.code = "E_TYPE_CONSTRAINT"
  in
  check "Show unknown type parameter constraint" rejected;
  expect_error "Show arity rejects extra argument" "E_TYPE_ARITY"
    "def render[T: Show](value: T) -> str:\n\
    \    return to_str(value)\n\n\
     def main()->unit:\n\
    \    print(render(1, 2))";
  let contract_contents =
    {pia|
#[expose: render]
def render[T: Show](value: T) -> str:
    return to_str(value)
|pia}
  in
  let render_contract () =
    Pia.contract_source ~source_name:"test.pia" ~contents:contract_contents
      ~options:Pia.Driver.default_options ()
  in
  match render_contract () with
  | Ok rendered -> (
      check "Show contract type_param_constraints"
        (string_contains rendered "\"name\":\"T\",\"constraints\":[\"Show\"]");
      match render_contract () with
      | Ok again -> check "Show contract reproducible" (again = rendered)
      | Error diagnostics ->
          check "Show contract reproducible" false;
          prerr_endline (Diagnostic.render_all diagnostics))
  | Error diagnostics ->
      check "Show contract type_param_constraints" false;
      prerr_endline (Diagnostic.render_all diagnostics)

let test_show_c_backend () =
  let directory = Filename.temp_file "pia-show" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "show.pia" in
  let source =
    {pia|
record Pair:
    value: int

enum Choice:
    Empty
    One(int)

def render[T: Show](value: T) -> str:
    return to_str(value)

def render_pair[T: Show](left: T, right: T) -> str:
    return to_str(left) + " " + to_str(right)

def main() -> unit:
    print(render(unit))
    print(render(true))
    print(render(1))
    print(render(1.5))
    print(render("x"))
    print(render(b"x"))
    print(render([1, 2]))
    print(render((1, "x")))
    print(render(Some(1)))
    print(render(Ok(1)))
    print(render(Err("x")))
    print(render(Pair(1)))
    print(render(Empty))
    print(render(One(1)))
    print(render_pair(1, 2))
    print(render_pair(Pair(1), Pair(2)))
|pia}
  in
  match
    Pia.build_source ~source_name ~contents:source
      ~options:Pia.Driver.default_options ()
  with
  | Error diagnostics ->
      check "Show C backend builds" false;
      prerr_endline (Diagnostic.render_all diagnostics)
  | Ok artifact ->
      let log_path = artifact ^ ".test.log" in
      let status =
        Sys.command
          (Filename.quote artifact ^ " > " ^ Filename.quote log_path ^ " 2>&1")
      in
      let output =
        let channel = open_in_bin log_path in
        Fun.protect
          ~finally:(fun () -> close_in_noerr channel)
          (fun () -> really_input_string channel (in_channel_length channel))
      in
      check "Show C backend builds" true;
      check "Show C backend runs" (status = 0);
      check_string "Show C backend output"
        (String.concat "\n"
           [
             "unit";
             "true";
             "1";
             "1.5";
             "x";
             "x";
             "[1, 2]";
             "(1, x)";
             "Some(1)";
             "Ok(1)";
             "Err(x)";
             "Pair(value=1)";
             "Empty";
             "One(1)";
             "1 2";
             "Pair(value=1) Pair(value=2)";
             "";
           ])
        output;
      if status <> 0 then prerr_endline output

let test_eq_constraint () =
  check_ok
    "Eq type constraint checked body per-call inference concrete types caller"
    {pia|
record Pair:
    value: int

def same[T: Eq](a: T, b: T) -> bool:
    return a == b

def diff[T: Eq](a: T, b: T) -> bool:
    return a != b

def caller[T: Eq](a: T, b: T) -> bool:
    return same(a, b)

def main() -> unit:
    print(same(1, 1))
    print(same(1.5, 1.5))
    print(same("x", "x"))
    print(same(b"x", b"x"))
    print(same(unit, unit))
    print(same(true, false))
    print(same([1], [1]))
    print(same((1, "x"), (1, "x")))
    print(same(Some(1), Some(1)))
    print(same(Ok(1), Ok(1)))
    print(same(Pair(1), Pair(1)))
    print(diff(1, 2))
    print(caller(1, 1))
    print(caller("x", "x"))
|pia};
  expect_error "Eq concrete conflict" "E_TYPE_MISMATCH"
    "def same[T: Eq](a: T, b: T) -> bool:\n\
    \    return a == b\n\n\
     def main()->unit:\n\
    \    print(same(1, \"x\"))";
  expect_error "Eq invalid function" "E_TYPE_CONSTRAINT"
    "def same[T: Eq](a: T, b: T) -> bool:\n\
    \    return a == b\n\n\
     def main()->unit:\n\
    \    let f = fn(a: int): a\n\
    \    print(same(f, f))";
  expect_error "Eq invalid exception" "E_TYPE_CONSTRAINT"
    "exception E\n\
     def same[T: Eq](a: T, b: T) -> bool:\n\
    \    return a == b\n\n\
     def main()->unit:\n\
    \    let e = E()\n\
    \    print(same(e, e))";
  expect_error "Eq caller bound required" "E_TYPE_CONSTRAINT"
    "def same[T: Eq](a: T, b: T) -> bool:\n\
    \    return a == b\n\
     def caller[T](a: T, b: T) -> bool:\n\
    \    return same(a, b)";
  expect_error "Eq Ordered does not imply Eq" "E_TYPE_CONSTRAINT"
    "def same[T: Eq](a: T, b: T) -> bool:\n\
    \    return a == b\n\
     def caller[T: Ordered](a: T, b: T) -> bool:\n\
    \    return same(a, b)";
  expect_error "Eq unknown constraint" "E_TYPE_CONSTRAINT"
    "def id[T: Equal](a: T) -> T:\n    return a";
  expect_error "Eq duplicate type parameter" "E_TYPE_PARAM"
    "def id[T: Eq, T](a: T) -> T:\n    return a";
  match
    Pia.contract_source ~source_name:"test.pia"
      ~contents:
        {pia|
#[expose: same]
def same[T: Eq](a: T, b: T) -> bool:
    return a == b
|pia}
      ~options:Pia.Driver.default_options ()
  with
  | Ok rendered ->
      check "Eq contract type_param_constraints"
        (string_contains rendered "\"name\":\"T\",\"constraints\":[\"Eq\"]")
  | Error diagnostics ->
      check "Eq contract type_param_constraints" false;
      prerr_endline (Diagnostic.render_all diagnostics)

let test_num_constraint () =
  check_ok
    "Num type constraint checked arithmetic per-call inference numeric \
     concrete caller"
    {pia|
def add[T: Num](a: T, b: T) -> T:
    return a + b

def sub[T: Num](a: T, b: T) -> T:
    return a - b

def mul[T: Num](a: T, b: T) -> T:
    return a * b

def div[T: Num](a: T, b: T) -> T:
    return a / b

def neg[T: Num](a: T) -> T:
    return -a

def caller[T: Num](a: T, b: T) -> T:
    return add(a, b)

def main() -> unit:
    print(add(1, 2))
    print(sub(1, 2))
    print(mul(1, 2))
    print(div(1, 2))
    print(neg(1))
    print(add(1.5, 2.5))
    print(sub(1.5, 2.5))
    print(mul(1.5, 2.5))
    print(div(1.5, 2.5))
    print(neg(1.5))
    print(caller(1, 2))
    print(caller(1.5, 2.5))
    print(add(1, 2) + mul(3, 4))
|pia};
  expect_error "Num concrete conflict" "E_TYPE_MISMATCH"
    "def add[T: Num](a: T, b: T) -> T:\n\
    \    return a + b\n\n\
     def main()->unit:\n\
    \    print(add(1, \"x\"))";
  expect_error "Num int float conflict" "E_TYPE_MISMATCH"
    "def add[T: Num](a: T, b: T) -> T:\n\
    \    return a + b\n\n\
     def main()->unit:\n\
    \    print(add(1, 1.5))";
  expect_error "Num invalid unit" "E_TYPE_CONSTRAINT"
    "def add[T: Num](a: T, b: T) -> T:\n\
    \    return a + b\n\n\
     def main()->unit:\n\
    \    print(add(unit, unit))";
  expect_error "Num invalid str" "E_TYPE_CONSTRAINT"
    "def add[T: Num](a: T, b: T) -> T:\n\
    \    return a + b\n\n\
     def main()->unit:\n\
    \    print(add(\"x\", \"y\"))";
  expect_error "Num invalid list" "E_TYPE_CONSTRAINT"
    "def add[T: Num](a: T, b: T) -> T:\n\
    \    return a + b\n\n\
     def main()->unit:\n\
    \    print(add([1], [2]))";
  expect_error "Num invalid function" "E_TYPE_CONSTRAINT"
    "def add[T: Num](a: T, b: T) -> T:\n\
    \    return a + b\n\n\
     def main()->unit:\n\
    \    let f = fn(a: int): a\n\
    \    print(add(f, f))";
  expect_error "Num rejects modulo" "E_TYPE_MISMATCH"
    "def remainder[T: Num](a: T, b: T) -> T:\n    return a % b";
  expect_error "Num rejects ordering" "E_TYPE_MISMATCH"
    "def smaller[T: Num](a: T, b: T) -> bool:\n    return a < b";
  expect_error "Num caller bound required" "E_TYPE_CONSTRAINT"
    "def add[T: Num](a: T, b: T) -> T:\n\
    \    return a + b\n\
     def caller[T](a: T, b: T) -> T:\n\
    \    return add(a, b)";
  expect_error "Num Ordered does not imply Num" "E_TYPE_CONSTRAINT"
    "def add[T: Num](a: T, b: T) -> T:\n\
    \    return a + b\n\
     def caller[T: Ordered](a: T, b: T) -> T:\n\
    \    return add(a, b)";
  expect_error "Num Eq does not imply Num" "E_TYPE_CONSTRAINT"
    "def add[T: Num](a: T, b: T) -> T:\n\
    \    return a + b\n\
     def caller[T: Eq](a: T, b: T) -> T:\n\
    \    return add(a, b)";
  expect_error "Num unknown constraint" "E_TYPE_CONSTRAINT"
    "def id[T: Number](a: T) -> T:\n    return a";
  expect_error "Num duplicate type parameter" "E_TYPE_PARAM"
    "def id[T: Num, T](a: T) -> T:\n    return a";
  match
    Pia.contract_source ~source_name:"test.pia"
      ~contents:
        {pia|
#[expose: add]
def add[T: Num](a: T, b: T) -> T:
    return a + b
|pia}
      ~options:Pia.Driver.default_options ()
  with
  | Ok rendered ->
      check "Num contract type_param_constraints"
        (string_contains rendered "\"name\":\"T\",\"constraints\":[\"Num\"]")
  | Error diagnostics ->
      check "Num contract type_param_constraints" false;
      prerr_endline (Diagnostic.render_all diagnostics)

let test_ordered_constraint () =
  check_ok
    "Ordered type constraint checked body per-call inference conflict-free \
     caller"
    {pia|
def min[T: Ordered](a: T, b: T) -> T:
    return a if a < b else b

def caller[T: Ordered](a: T, b: T) -> T:
    return min(a, b)

def main() -> unit:
    print(min(1, 2))
    print(min(1.5, 2.0))
    print(min("a", "b"))
    print(min(b"a", b"b"))
    print(caller(1, 2))
    print(caller("a", "b"))
|pia};
  expect_error "Ordered concrete conflict" "E_TYPE_CONSTRAINT"
    "def min[T: Ordered](a: T, b: T) -> T:\n\
    \    return a if a < b else b\n\n\
     def main()->unit:\n\
    \    print(min(unit, unit))";
  expect_error "Ordered type conflict" "E_TYPE_MISMATCH"
    "def min[T: Ordered](a: T, b: T) -> T:\n\
    \    return a if a < b else b\n\n\
     def main()->unit:\n\
    \    print(min(1, \"x\"))";
  expect_error "Ordered caller bound required" "E_TYPE_CONSTRAINT"
    "def min[T: Ordered](a: T, b: T) -> T:\n\
    \    return a if a < b else b\n\
     def caller[T](a: T, b: T) -> T:\n\
    \    return min(a, b)";
  expect_error "Ordered unknown constraint" "E_TYPE_CONSTRAINT"
    "def id[T: Frobnicate](a: T) -> T:\n    return a";
  expect_error "Ordered duplicate type parameter" "E_TYPE_PARAM"
    "def id[T: Ordered, T](a: T) -> T:\n    return a";
  expect_error "Ordered conflict inference" "E_TYPE_CONSTRAINT"
    "def min[T: Ordered](a: T, b: T) -> T:\n\
    \    return a if a < b else b\n\n\
     def main()->unit:\n\
    \    print(min([1], [2]))";
  match
    Pia.contract_source ~source_name:"test.pia"
      ~contents:
        {pia|
#[expose: min]
def min[T: Ordered](a: T, b: T) -> T:
    return a if a < b else b
|pia}
      ~options:Pia.Driver.default_options ()
  with
  | Ok rendered ->
      check "Ordered contract type_param_constraints"
        (string_contains rendered "\"type_params\":[\"T\"]"
        && string_contains rendered
             "\"name\":\"T\",\"constraints\":[\"Ordered\"]")
  | Error diagnostics ->
      check "Ordered contract type_param_constraints" false;
      prerr_endline (Diagnostic.render_all diagnostics)

let test_closures () =
  check_ok "closure capture shadowing inferred returns"
    {pia|
def apply(transform: int -> int, value: int) -> int:
    return transform(value)

def main() -> unit:
    let mut total = 1
    let add = fn(value: int) -> int:
        total = total + value
        return total
    print(add(1))
    print(total)
    let transform = fn(value: int): value + 1
    print(apply(transform, 2))
    let value = 10
    let shadow = fn(value: int): value + 1
    print(shadow(3))
    print(value)
|pia}

let test_first_class_constructors_builtins () =
  let directory =
    Filename.temp_file "pia-first-class-constructors-builtins" ".pia"
  in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "first_class.pia" in
  let source =
    {pia|
from std_string import trim, starts_with, ends_with, replace, split, join

record Box[T]:
    value: T

enum Choice[T]:
    Empty
    One(T)
    Two(T, T)

exception Payload(int, str)

def main() -> unit:
    let make_box = Box
    print(make_box(1).value)
    let make_one = One
    match make_one("x"):
        case Empty:
            print(0)
        case One(value):
            print(value)
        case Two(_, _):
            print(0)
    let make_two = Two
    match make_two(1, 2):
        case Empty:
            print(0)
        case One(_):
            print(0)
        case Two(left, right):
            print(left + right)
    let make_nullary = Empty
    match make_nullary():
        case Empty:
            print("empty")
        case One(_):
            print("one")
        case Two(_, _):
            print("two")
    let make_some = Some
    match make_some(1):
        case None:
            print(0)
        case Some(value):
            print(value + 1)
    let make_ok = Ok
    match make_ok(1):
        case Ok(value):
            print(value)
        case Err(_):
            print(0)
    let make_err = Err
    match make_err("x"):
        case Ok(_):
            print(0)
        case Err(value):
            print(value)
    let make_exception = Payload
    try:
        raise make_exception(1, "x")
    case Payload(code, message):
        print(code)
        print(message)
    let show = print
    show("shown")
    let stringify = to_str
    print(stringify(1))
    let trim_it = trim
    print(trim_it(" x "))
    let check_prefix = starts_with
    print(check_prefix("hello", "he"))
    let check_suffix = ends_with
    print(check_suffix("hello", "lo"))
    let replace_it = replace
    print(replace_it("a,b", ",", ";"))
    let split_it = split
    print(split_it("a,b", ","))
    let join_it = join
    print(join_it(["a", "b"], ","))
    let stop = assert
    stop(true)
|pia}
  in
  let source_channel = open_out_bin source_name in
  Fun.protect
    ~finally:(fun () -> close_out_noerr source_channel)
    (fun () -> output_string source_channel source);
  match
    Pia.build_source ~source_name ~contents:source
      ~options:Pia.Driver.default_options ()
  with
  | Error diagnostics ->
      check "first class constructors builtins generated C builds" false;
      prerr_endline (Diagnostic.render_all diagnostics)
  | Ok artifact ->
      let output_path = artifact ^ ".test.log" in
      let status =
        Sys.command
          (Filename.quote artifact ^ " > " ^ Filename.quote output_path
         ^ " 2>&1")
      in
      let output =
        let channel = open_in_bin output_path in
        Fun.protect
          ~finally:(fun () -> close_in_noerr channel)
          (fun () -> really_input_string channel (in_channel_length channel))
      in
      check "first class constructors builtins generated C builds" true;
      check "first class constructors builtins generated C runs" (status = 0);
      check "first class constructors builtins output"
        (List.for_all
           (fun item -> string_contains output item)
           [
             "1";
             "x";
             "3";
             "empty";
             "2";
             "x";
             "1";
             "shown";
             "x";
             "true";
             "a;b";
             "[a, b]";
             "a,b";
           ]);
      if status <> 0 then prerr_endline output

let test_named_fn_calls () =
  let directory = Filename.temp_file "pia-named-fn-calls" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "named_fn.pia" in
  let source =
    {pia|
def main() -> unit:
    let add = fn(a: int, b: int, c: int): a + b + c
    print(add(a=1, b=2, c=3))
    print(add(c=3, b=2, a=1))
    print(add(1, c=3, b=2))
    print(add(1, b=2, c=3))
    print(add(a=1, 2, c=3))
    print(add(1, a=2, c=3))
    let rec sum = fn(a: int, b: int): a + b
    print(sum(b=2, a=1))
    let shadow = fn(a: int, b: int): a - b
    print(shadow(b=1, a=2))
|pia}
  in
  let source_channel = open_out_bin source_name in
  Fun.protect
    ~finally:(fun () -> close_out_noerr source_channel)
    (fun () -> output_string source_channel source);
  match
    Pia.build_source ~source_name ~contents:source
      ~options:Pia.Driver.default_options ()
  with
  | Error diagnostics ->
      check "named fn calls generated C builds" false;
      prerr_endline (Diagnostic.render_all diagnostics)
  | Ok artifact ->
      let output_path = artifact ^ ".test.log" in
      let status =
        Sys.command
          (Filename.quote artifact ^ " > " ^ Filename.quote output_path
         ^ " 2>&1")
      in
      let output =
        let channel = open_in_bin output_path in
        Fun.protect
          ~finally:(fun () -> close_in_noerr channel)
          (fun () -> really_input_string channel (in_channel_length channel))
      in
      check "named fn calls generated C builds" true;
      check "named fn calls generated C runs" (status = 0);
      check_string "named fn calls mixed reorder output"
        (String.concat "\n" [ "6"; "6"; "6"; "6"; "6"; "6"; "3"; "1"; "" ])
        output;
      if status <> 0 then prerr_endline output

let test_named_fn_calls_rejections () =
  let prefix =
    "def main() -> unit:\n\
    \    let add = fn(a: int, b: int, c: int): a + b + c\n\
    \    print("
  in
  let suffix = ")\n" in
  expect_error "named fn duplicate" "E_TYPE_ARITY"
    (prefix ^ "add(a=1, a=2, b=3, c=4)" ^ suffix);
  expect_error "named fn unknown" "E_TYPE_ARITY"
    (prefix ^ "add(a=1, b=2, c=3, other=4)" ^ suffix);
  expect_error "named fn missing" "E_TYPE_MISMATCH"
    "def main() -> unit:\n\
    \    let add = fn(a: int, b: int, c: int): a + b + c\n\
    \    let x: int = add(a=1, b=2)\n\
    \    unit";
  expect_error "named fn conflict" "E_TYPE_MISMATCH"
    (prefix ^ "add(a=1, b=2, c=\"x\")" ^ suffix);
  expect_error "named fn mixed duplicate positional" "E_TYPE_ARITY"
    (prefix ^ "add(1, a=2, b=3, c=4)" ^ suffix)

let test_named_fn_contract () =
  match
    Pia.contract_source ~source_name:"test.pia"
      ~contents:
        {pia|
#[expose: make]
def make():
    return fn(a: int, b: int): a + b
|pia}
      ~options:Pia.Driver.default_options ()
  with
  | Ok rendered ->
      check "named fn checked type + contract rendering"
        (string_contains rendered "(a: int, b: int) -> int")
  | Error diagnostics ->
      check "named fn checked type + contract rendering" false;
      prerr_endline (Diagnostic.render_all diagnostics);
      let checked =
        Pia__Check.TFunNamed
          ( [ ("a", Pia__Check.TInt, None); ("b", Pia__Check.TInt, None) ],
            Pia__Check.TInt )
      in
      let _ = checked in
      ()

let test_named_fn_type_rendering () =
  let checked =
    Pia__Check.TFunNamed
      ( [ ("a", Pia__Check.TInt, None); ("b", Pia__Check.TInt, None) ],
        Pia__Check.TInt )
  in
  check_string "named fn type rendering" "(a: int, b: int) -> int"
    (Pia__Check.type_name checked)

let test_optional_fn_params () =
  let directory = Filename.temp_file "pia-optional-fn-params" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "optional_fn.pia" in
  let source =
    {pia|
def tap(value: int) -> int:
    print(value)
    return value

def main() -> unit:
    let add = fn(a: int, b: int, c: int = 1): a + b + c
    print(add(1))
    print(add(1, 2))
    print(add(1, 2, 3))
    print(add(1)(2))
    print(add(1)(c=3, b=2))
    print(add(1, c=3)(2))
    print(add(1, c=3)(b=2))
    print(add(a=1)(b=2, c=3))
    print(add(1, 2))
    print(add(1, c=3, b=2))
    print(add(1, b=2, c=3))
    print(add(a=1, b=2, c=3))
    print(add(c=3, b=2, a=1))
    let ordered = fn(a: int, b: int, c: int = 2): a + b + c
    print(ordered(c=tap(3), a=tap(1), b=tap(2)))
    let checked_default = fn(a: int, b: int = tap(5)): a + b
    print(checked_default(1))
    let conflict = fn(a: int, b: int = 1): a + b
    print(conflict(1, b=2))
    let shadow = fn(a: int, b: int = 10): a + b
    let inner = fn(b: int): shadow(1, b=b)
    print(inner(3))
|pia}
  in
  let source_channel = open_out_bin source_name in
  Fun.protect
    ~finally:(fun () -> close_out_noerr source_channel)
    (fun () -> output_string source_channel source);
  match
    Pia.build_source ~source_name ~contents:source
      ~options:Pia.Driver.default_options ()
  with
  | Error diagnostics ->
      check "optional fn generated C builds" false;
      prerr_endline (Diagnostic.render_all diagnostics)
  | Ok artifact ->
      let output_path = artifact ^ ".test.log" in
      let status =
        Sys.command
          (Filename.quote artifact ^ " > " ^ Filename.quote output_path
         ^ " 2>&1")
      in
      let output =
        let channel = open_in_bin output_path in
        Fun.protect
          ~finally:(fun () -> close_in_noerr channel)
          (fun () -> really_input_string channel (in_channel_length channel))
      in
      check "optional fn generated C builds" true;
      check "optional fn generated C runs" (status = 0);
      check
        "optional fn named mixed reordered partial checked defaults order \
         shadowing"
        (let lines = String.split_on_char '\n' output in
         let contains line = List.mem line lines in
         List.for_all contains [ "3"; "4"; "5"; "6"; "1"; "2" ]);
      if status <> 0 then prerr_endline output

let test_optional_fn_rejections () =
  let checked name source = expect_error name "E_TYPE_MISMATCH" source in
  checked "optional fn checked default conflict"
    "def main() -> unit:\n\
    \    let f = fn(a: int, b: int = \"x\"): a + b\n\
    \    unit";
  expect_error "optional fn checked default required ordering" "E_TYPE_PARAM"
    "def main() -> unit:\n    let f = fn(a: int = 1, b: int): a + b\n    unit";
  expect_error "optional fn checked default duplicate" "E_TYPE_PARAM"
    "def main() -> unit:\n    let f = fn(a: int, a: int = 1): a\n    unit";
  expect_error "optional fn checked default unknown field" "E_TYPE_ARITY"
    "def main() -> unit:\n\
    \    let f = fn(a: int, b: int = 1): a + b\n\
    \    print(f(1, other=2))\n\
    \    unit";
  expect_error "optional fn checked default missing" "E_TYPE_MISMATCH"
    "def main() -> unit:\n\
    \    let f = fn(a: int, b: int = 1): a + b\n\
    \    let x: int = f(b=1)\n\
    \    unit";
  expect_error "optional fn checked default conflict" "E_TYPE_MISMATCH"
    "def main() -> unit:\n\
    \    let f = fn(a: int, b: int = 1): a + b\n\
    \    print(f(1, b=\"x\"))\n\
    \    unit"

let test_optional_fn_contract () =
  match
    Pia.contract_source ~source_name:"test.pia"
      ~contents:
        {pia|
#[expose: make]
def make():
    return fn(a: int, b: int = 1, c: str = "x"): a + b
|pia}
      ~options:Pia.Driver.default_options ()
  with
  | Ok rendered ->
      check "optional fn checked type + contract rendering"
        (string_contains rendered "a: int"
        && string_contains rendered "b: int =?"
        && string_contains rendered "c: str =?")
  | Error diagnostics ->
      check "optional fn checked type + contract rendering" false;
      prerr_endline (Diagnostic.render_all diagnostics)

let test_partial_application () =
  let directory = Filename.temp_file "pia-partial-application" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "partial.pia" in
  let source =
    {pia|
def tap(value: int) -> int:
    print(value)
    return value

def top_add(a: int, b: int, c: int) -> int:
    return a + b + c

def main() -> unit:
    let add = fn(a: int, b: int, c: int): a + b + c
    let add1 = add(tap(1))
    print("between")
    let add12 = add1(tap(2))
    print("before-final")
    print(add12(tap(3)))
    print(add(1)(2)(3))
    let add_other = add(10)
    print(add_other(1)(1))
    print(add1(3)(4))
    print(top_add(1)(2)(3))
|pia}
  in
  let source_channel = open_out_bin source_name in
  Fun.protect
    ~finally:(fun () -> close_out_noerr source_channel)
    (fun () -> output_string source_channel source);
  match
    Pia.build_source ~source_name ~contents:source
      ~options:Pia.Driver.default_options ()
  with
  | Error diagnostics ->
      check "partial application generated C builds" false;
      prerr_endline (Diagnostic.render_all diagnostics)
  | Ok artifact ->
      let output_path = artifact ^ ".test.log" in
      let status =
        Sys.command
          (Filename.quote artifact ^ " > " ^ Filename.quote output_path
         ^ " 2>&1")
      in
      let output =
        let channel = open_in_bin output_path in
        Fun.protect
          ~finally:(fun () -> close_in_noerr channel)
          (fun () -> really_input_string channel (in_channel_length channel))
      in
      check "partial application generated C builds" true;
      check "partial application generated C runs" (status = 0);
      check_string "partial application chaining independence order"
        (String.concat "\n"
           [
             "1";
             "between";
             "2";
             "before-final";
             "3";
             "6";
             "6";
             "12";
             "8";
             "6";
             "";
           ])
        output;
      if status <> 0 then prerr_endline output

let test_closure_c_backend () =
  let directory = Filename.temp_file "pia-closures" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "closures.pia" in
  let source =
    {pia|
def make_counter() -> int -> int:
    let mut count = 0
    return fn(dummy: int) -> int:
        count = count + 1
        return count

def make_adder(value: int) -> int -> int:
    let extra = value + 1
    return fn(amount: int) -> int:
        return value + extra + amount

def main() -> unit:
    let mut total = 10
    let add = fn(value: int) -> int:
        total = total + value
        return total
    print(add(1))
    print(add(2))
    print(total)
    let first = make_counter()
    let second = make_counter()
    print(first(0))
    print(first(0))
    print(second(0))
    print(first(0))
    let add3 = make_adder(2)
    print(add3(3))
    let shadow = fn(value: int): value + 1
    print(shadow(1))
    let rec fact = fn(n: int): n if n <= 1 else n * fact(n - 1)
    print(fact(5))
|pia}
  in
  match
    Pia.build_source ~source_name ~contents:source
      ~options:Pia.Driver.default_options ()
  with
  | Error diagnostics ->
      check "closure C backend builds" false;
      prerr_endline (Diagnostic.render_all diagnostics)
  | Ok artifact ->
      let log_path = artifact ^ ".test.log" in
      let status =
        Sys.command
          (Filename.quote artifact ^ " > " ^ Filename.quote log_path ^ " 2>&1")
      in
      let output =
        let channel = open_in_bin log_path in
        Fun.protect
          ~finally:(fun () -> close_in_noerr channel)
          (fun () -> really_input_string channel (in_channel_length channel))
      in
      check "closure C backend builds" true;
      check "closure C backend runs" (status = 0);
      check_string "closure C backend output"
        (String.concat "\n"
           [ "11"; "13"; "13"; "1"; "2"; "1"; "3"; "8"; "2"; "120"; "" ])
        output;
      if status <> 0 then prerr_endline output

let test_closure_environment_equality () =
  check_ok "closure environment equality"
    {pia|
def make_counter() -> int -> int:
    let mut count = 0
    return fn(dummy: int) -> int:
        count = count + 1
        return count

def main() -> unit:
    let first = make_counter()
    let second = make_counter()
    let alias = first
    print(first == second)
    print(first == alias)
|pia}

let test_closures_in_generic_functions () =
  check_ok "closures inside generic functions"
    {pia|
def id[T](value: T) -> T:
    let transform = fn(inner: T) -> T:
        return inner
    return transform(value)

def wrap[T](value: T) -> option[T]:
    let make = fn(inner: T) -> option[T]:
        return Some(inner)
    return make(value)

def main() -> unit:
    print(id(1))
    print(id("x"))
    match wrap(3):
        case Some(value):
            print(value)
        case None:
            print(0)
|pia}

let test_nested_modules () =
  check_ok "nested module registration namespacing exposure shadowing"
    {pia|
module Inner:
    #[expose: inc, Public, make]

    type Number = int

    record Public:
        value: int

    def inc(value: int) -> int:
        return value + 1

    def make(value: int) -> Public:
        return Public(value=value)

    def hidden(value: int) -> int:
        return value - 1

def inc(value: int) -> int:
    return value + 100

def main() -> unit:
    let value = 1
    print(inc(value))
    print(Inner.inc(value))
    print(Inner.inc(value))
    let item: Inner.Public = Inner.make(4)
    print(item.value)
|pia}

let test_nested_module_exposure_rejection () =
  let directory = Filename.temp_file "pia-nested" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let inner_path = Filename.concat directory "inner.pia" in
  let main_path = Filename.concat directory "main.pia" in
  let write_file path contents =
    let channel = open_out_bin path in
    Fun.protect
      ~finally:(fun () -> close_out_noerr channel)
      (fun () -> output_string channel contents)
  in
  write_file inner_path
    {pia|
module Inner:
    #[expose: visible]
    def visible() -> unit:
        unit
    def hidden() -> unit:
        unit
|pia};
  let check_source source =
    Pia.check_source ~source_name:main_path ~contents:source
      ~options:Pia.Driver.default_options ()
  in
  (match
     check_source
       "from inner.Inner import hidden\n\ndef main() -> unit:\n    hidden()"
   with
  | Error diagnostics ->
      check "nested module private name rejected"
        (List.exists
           (fun reported -> reported.Diagnostic.code = "E_IMPORT_UNEXPOSED")
           diagnostics)
  | Ok () -> check "nested module private name rejected" false);
  match
    check_source
      "from inner.Inner import visible\n\ndef main() -> unit:\n    visible()"
  with
  | Ok () -> check "nested module exposed name accepted" true
  | Error diagnostics ->
      check "nested module exposed name accepted" false;
      prerr_endline (Diagnostic.render_all diagnostics)

let test_nested_module_contract () =
  let source_name = "nested_contract.pia" in
  let contents =
    {pia|
module Inner:
    #[expose: inc, Public, value]
    type HiddenAlias = int
    record Public:
        value: int
        hidden: int
    value = 1
    def inc(value: int) -> int:
        return value + hidden_helper(value)
    def hidden_helper(value: int) -> int:
        return value
|pia}
  in
  let checked =
    Pia__Pia_driver.check_source ~source_name ~contents
      ~options:
        {
          Pia__Pia_driver.release = false;
          unseal = [];
          legacy_visibility = false;
          no_expose_all = false;
        }
  in
  match
    List.find_opt
      (fun (module_ : Pia__Check_driver.checked_module) ->
        module_.checked_module_name = "nested_contract::Inner")
      checked.modules
  with
  | None ->
      check "nested module contract generated" false;
      prerr_endline "nested module not found"
  | Some nested ->
      let rendered =
        Pia__Contract.generate ~registry:checked.registry
          ~checked_modules:checked.modules nested
      in
      check "nested module contract generated" true;
      check "nested module contract names"
        (string_contains rendered "\"name\":\"inc\""
        && string_contains rendered "\"name\":\"Public\"");
      check "nested module contract origin"
        (string_contains rendered source_name);
      check "nested module contract excludes hidden"
        ((not (string_contains rendered "hidden_helper"))
        && not (string_contains rendered "HiddenAlias"));
      check "nested module contract fields"
        (string_contains rendered "\"name\":\"value\"");
      let rendered_again =
        Pia__Contract.generate ~registry:checked.registry
          ~checked_modules:checked.modules nested
      in
      check "nested module contract reproducible" (rendered = rendered_again)

let test_nested_module_c_backend () =
  let directory = Filename.temp_file "pia-nested-c" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "nested.pia" in
  let source =
    {pia|
module Inner:
    #[expose: Public, Shape, Empty, One, value, inc, id, Problem, render, Deep]

    record Public:
        value: int

    enum Shape:
        Empty
        One(int)

    value = 5

    def inc(value: int) -> int:
        return value + 1

    def id[T](value: T) -> T:
        return value

    def render(shape: Shape) -> int:
        match shape:
            case Empty | One(_):
                return 1
            case _:
                return 0

    exception Problem(str)

    module Deep:
        #[expose: add]
        def add(left: int, right: int) -> int:
            return inc(left) + right

def main() -> unit:
    let item: Inner.Public = Inner.Public(value=3)
    let mut changed = item
    changed.value = Inner.inc(changed.value)
    print(Inner.value + Inner.inc(1))
    print(changed.value)
    print(Inner.id("x"))
    print(Inner.id(2))
    print(Inner.render(Inner.One(1)))
    print(Inner.Deep.add(1, 2))
    match Inner.Empty:
        case Inner.Empty:
            print("empty")
        case Inner.One(value):
            print(value)
        case _:
            print(0)
    let output = try:
        raise Inner.Problem("x")
    case Inner.Problem(message):
        message
    case _:
        "no"
    print(output)
    let inc = fn(value: int): value + 100
    print(inc(1))
    print(Inner.inc(1))
|pia}
  in
  match
    Pia.build_source ~source_name ~contents:source
      ~options:Pia.Driver.default_options ()
  with
  | Error diagnostics ->
      check "nested module C backend builds" false;
      prerr_endline (Diagnostic.render_all diagnostics)
  | Ok artifact ->
      let log_path = artifact ^ ".test.log" in
      let status =
        Sys.command
          (Filename.quote artifact ^ " > " ^ Filename.quote log_path ^ " 2>&1")
      in
      let output =
        let channel = open_in_bin log_path in
        Fun.protect
          ~finally:(fun () -> close_in_noerr channel)
          (fun () -> really_input_string channel (in_channel_length channel))
      in
      check "nested module C backend builds" true;
      check "nested module C backend runs" (status = 0);
      check_string "nested module C backend output"
        (String.concat "\n"
           [ "7"; "4"; "x"; "2"; "1"; "4"; "empty"; "x"; "101"; "2"; "" ])
        output;
      if status <> 0 then prerr_endline output

let test_rejections () =
  expect_error "unknown function" "E_TYPE_UNKNOWN"
    "def main() -> unit:\n    missing(1)";
  expect_error "closure duplicate parameter" "E_TYPE_PARAM"
    "def main() -> unit:\n    let f = fn(x: int, x: int): x\n    unit";
  expect_error "closure result type conflict" "E_TYPE_MISMATCH"
    "def main() -> unit:\n\
    \    let f = fn(x: int) -> int:\n\
    \        return \"x\"\n\
    \    unit";
  expect_error "closure call type conflict" "E_TYPE_MISMATCH"
    "def main() -> unit:\n    let f = fn(x: int): x + 1\n    print(f(\"x\"))";
  expect_error "generic body cannot constrain type parameter" "E_TYPE_MISMATCH"
    "def id[T](value: T) -> T:\n    return 1";
  expect_error "generic call type conflict" "E_TYPE_MISMATCH"
    "def choose[T](left: T, right: T) -> T:\n\
    \    return left\n\n\
     def main() -> unit:\n\
    \    print(choose(1, \"x\"))";
  expect_error "duplicate type parameter" "E_TYPE_PARAM"
    "def id[T, T](value: T) -> T:\n    return value";
  expect_error "try handler type" "E_TYPE_MISMATCH"
    "exception E\n\n\
     def f() -> int:\n\
    \    return try:\n\
    \        raise E\n\
    \    case E:\n\
    \        \"x\"";
  expect_error "unknown exception constructor" "E_MATCH_PATTERN_CONSTRUCTOR"
    "exception E\n\n\
     def f() -> unit:\n\
    \    try:\n\
    \        raise E\n\
    \    case Missing:\n\
    \        unit";
  expect_error "list element immutable" "E_MUTABILITY"
    "def main() -> unit:\n    let xs = [1]\n    xs[0] = 2";
  expect_error "list element type" "E_TYPE_MISMATCH"
    "def main() -> unit:\n    let mut xs = [1]\n    xs[0] = \"x\"";
  expect_error "recursive type alias rejected" "E_TYPE_ALIAS_CYCLE"
    "type A = A\n\ndef main() -> unit:\n    unit";
  expect_error "or-pattern variable mismatch rejected" "E_MATCH_PATTERN_VARS"
    "def f(x: option[int]) -> int:\n\
    \    match x:\n\
    \        case Some(value) | None:\n\
    \            return 1";
  expect_error "field assignment immutable" "E_MUTABILITY"
    "record R:\n    x: int\n\ndef f() -> unit:\n    let r = R(1)\n    r.x = 2";
  expect_error "field assignment type" "E_TYPE_MISMATCH"
    "record R:\n\
    \    x: int\n\n\
     def f() -> unit:\n\
    \    let mut r = R(1)\n\
    \    r.x = \"x\"";
  expect_error "unknown type" "E_TYPE_UNKNOWN"
    "def f(x: Nope) -> unit:\n    unit";
  expect_error "type mismatch" "E_TYPE_MISMATCH"
    "def main() -> int:\n    return \"x\"";
  expect_error "unknown field" "E_TYPE_FIELD_UNKNOWN"
    "record C:\n    x: int\n\ndef f(c: C) -> int:\n    return c.y";
  expect_error "non exhaustive match" "E_MATCH_NON_EXHAUSTIVE"
    "def f(x: bool) -> int:\n\
    \    match x:\n\
    \        case true:\n\
    \            return 1";
  expect_error "immutable assignment" "E_MUTABILITY"
    "def main() -> unit:\n    let x = 1\n    x = 2";
  expect_error "unknown expose" "E_EXPOSE_UNKNOWN"
    "#[expose: missing]\n\ndef main() -> unit:\n    unit";
  expect_error "constructor arity" "E_MATCH_PATTERN_ARITY"
    "enum C:\n\
    \    A\n\
    \    B\n\n\
     def f(c: C) -> int:\n\
    \    match c:\n\
    \        case A(1):\n\
    \            return 1\n\
    \        case _:\n\
    \            return 2";
  expect_error "pure violation" "E_PURE_VIOLATION"
    "#[effect: pure]\n\ndef main() -> unit:\n    print(\"x\")";
  expect_error "cap outside module" "E_CAP_OUTSIDE_MODULE"
    "#[cap:]\n\n\
     def main() -> unit:\n\
    \    with stdio: Stdio:\n\
    \        print(\"x\")";
  expect_error "cap missing caller" "E_CAP_MISSING_CALLER"
    "def _placeholder() -> unit:\n\
    \    unit\n\n\
     #[cap: stdio]\n\
     def inner() -> unit:\n\
    \    print(\"x\")\n\n\
     #[cap:]\n\
     def main() -> unit:\n\
    \    inner()";
  expect_error "secret public" "E_SECRET_PUBLIC"
    "#[data: secret]\n\
     API_KEY = \"x\"\n\n\
     def main() -> unit:\n\
    \    print(API_KEY)";
  expect_error "lexer attribute comment disambiguation"
    "E_LEX_UNTERMINATED_STRING" "def main() -> unit:\n    print(f\"x={\")"

let test_cross_module () =
  let directory = Filename.temp_file "pia-modules" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let storage_path = Filename.concat directory "storage.pia" in
  let main_path = Filename.concat directory "main.pia" in
  let write_file path contents =
    let channel = open_out_bin path in
    Fun.protect
      ~finally:(fun () -> close_out_noerr channel)
      (fun () -> output_string channel contents)
  in
  write_file storage_path
    {pia|
#[expose: Config, public_read]

record Config:
    host: str
    port: int = 443

def public_read(path: str) -> bytes:
    return b""

def _raw_read(path: str) -> bytes:
    return b""
|pia};
  let check_with options contents =
    Pia.check_source ~source_name:main_path ~contents ~options ()
  in
  let check_default contents = check_with Pia.Driver.default_options contents in
  (match
     check_default
       "from storage import _raw_read\n\ndef main() -> unit:\n    unit"
   with
  | Error diagnostics ->
      check "private import rejected"
        (List.exists
           (fun reported -> reported.Diagnostic.code = "E_IMPORT_UNEXPOSED")
           diagnostics)
  | Ok () -> check "private import rejected" false);
  let unseal = { Pia.Driver.default_options with unseal = [ "storage" ] } in
  (match
     check_with unseal
       "from storage import _raw_read\n\n\
        def main() -> unit:\n\
       \    print(len(_raw_read(\"x\")))"
   with
  | Ok () -> check "explicit unseal opens import and call" true
  | Error diagnostics ->
      check "explicit unseal opens import and call" false;
      prerr_endline (Diagnostic.render_all diagnostics));
  (match
     check_default
       "from storage import public_read as read\n\n\
        def main() -> unit:\n\
       \    print(len(read(\"x\")))"
   with
  | Ok () -> check "cross-module alias" true
  | Error diagnostics ->
      check "cross-module alias" false;
      prerr_endline (Diagnostic.render_all diagnostics));
  match
    check_default
      "from storage import Config\n\n\
       def make() -> Config:\n\
      \    return Config(host=1)"
  with
  | Error diagnostics ->
      check "cross-module field type checked"
        (List.exists
           (fun reported -> reported.Diagnostic.code = "E_TYPE_MISMATCH")
           diagnostics)
  | Ok () -> check "cross-module field type checked" false

let test_contract () =
  match
    Pia.contract_source ~source_name:"test.pia"
      ~contents:
        {pia|
#[expose: Config, make, version]
#[cap: stdio]
#[effect: stdio]
#[trust: signed "release-key.pub", hash "sha256:abc"]
#[policy: no_dynamic_eval]

record Config:
    host: str
    port: int = 443

def make(host: str) -> Config:
    return Config(host=host)

version = 1
|pia}
      ~options:Pia.Driver.default_options ()
  with
  | Error diagnostics ->
      check "contract generated" false;
      prerr_endline (Diagnostic.render_all diagnostics)
  | Ok rendered ->
      check "contract generated" true;
      check "contract includes schema"
        (string_contains rendered "\"schema_version\":\"0.1\"");
      check "contract includes exposed only"
        (string_contains rendered "\"name\":\"make\"");
      check "contract excludes internals"
        (not (string_contains rendered "_raw"));
      check "contract includes caps"
        (string_contains rendered "\"module_cap_ceiling\":[\"stdio\"]");
      check "contract includes effects"
        (string_contains rendered "\"effect_module_ceiling\":[\"stdio\"]");
      check "contract includes trust"
        (string_contains rendered "release-key.pub");
      check "contract includes hash" (string_contains rendered "sha256:");
      check "contract includes field defaults"
        (string_contains rendered "\"name\":\"port\"");
      check "contract includes has_default"
        (string_contains rendered "\"has_default\":true");
      check "contract includes policy"
        (string_contains rendered "no_dynamic_eval")

let test_c_backend () =
  let directory = Filename.temp_file "pia-test" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "pia_regression.pia" in
  let source =
    {pia|
#[expose: main]

def main() -> unit:
    let total = 1 + 2
    print(f"total={total}")
|pia}
  in
  match
    Pia.build_source ~source_name ~contents:source
      ~options:Pia.Driver.default_options ()
  with
  | Error diagnostics ->
      check "C backend builds" false;
      prerr_endline (Diagnostic.render_all diagnostics)
  | Ok artifact ->
      check "C backend builds" (Sys.file_exists artifact);
      let log_path = artifact ^ ".test.log" in
      let status =
        Sys.command
          (Filename.quote artifact ^ " > " ^ Filename.quote log_path ^ " 2>&1")
      in
      let output =
        let channel = open_in_bin log_path in
        Fun.protect
          ~finally:(fun () -> close_in_noerr channel)
          (fun () -> really_input_string channel (in_channel_length channel))
      in
      check "C backend runs" (status = 0);
      check_string "C backend output" "total=3\n" output

let test_extended_c_backend () =
  let directory = Filename.temp_file "pia-extended" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "extended.pia" in
  let source =
    {pia|
from std_string import trim, lower, replace, split, join

record User:
    name: str
    age: int

enum Shape:
    Named(value: int, label: str, extra: bool)
    Other

def inc(x: int) -> int:
    return x + 1

def apply(f: int -> int, value: int) -> int:
    return f(value)

def check_guard() -> bool:
    print("guard")
    return true

def main() -> unit:
    match 1:
        case 1 | 2:
            print("or")
        case _:
            print("no")
    match Named(value=3, label="x", extra=true):
        case Named(label="x", value=number, extra=_):
            print(number)
        case Named(extra=_, label=_, value=_):
            print(0)
        case Other:
            print(0)
    let mut user = User(name="pia", age=1)
    user.age = user.age + 1
    print(user.age)
    print(apply(inc, 4))
    print(trim(" pia ") + lower("ABC"))
    print(replace("a,b", ",", "-"))
    print(split("a,b,c", ","))
    print(join(["a", "b"], "-"))
    match Some(1):
        case Some(_) | Some(1) if check_guard():
            print("or-guard")
        case _:
            print("no")
|pia}
  in
  match
    Pia.build_source ~source_name ~contents:source
      ~options:Pia.Driver.default_options ()
  with
  | Error diagnostics ->
      check "extended C backend builds" false;
      prerr_endline (Diagnostic.render_all diagnostics)
  | Ok artifact ->
      let log_path = artifact ^ ".test.log" in
      let status =
        Sys.command
          (Filename.quote artifact ^ " > " ^ Filename.quote log_path ^ " 2>&1")
      in
      let output =
        let channel = open_in_bin log_path in
        Fun.protect
          ~finally:(fun () -> close_in_noerr channel)
          (fun () -> really_input_string channel (in_channel_length channel))
      in
      check "extended C backend builds" true;
      check "extended C backend runs" (status = 0);
      check_string "extended C backend output"
        (String.concat "\n"
           [
             "or";
             "3";
             "2";
             "5";
             "piaabc";
             "a-b";
             "[a, b, c]";
             "a-b";
             "guard";
             "or-guard";
             "";
           ])
        output;
      if output <> "" && status <> 0 then prerr_endline output

let test_test_snapshots () =
  let project_root =
    match Sys.getenv_opt "DUNE_SOURCEROOT" with
    | Some root -> root
    | None -> Sys.getcwd ()
  in
  let executable = Filename.concat project_root "_build/default/bin/main.exe" in
  let directory = Filename.temp_file "pia-test-snapshots" ".tmp" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "sample_test.pia" in
  let snapshot_name = Filename.concat directory "sample_test.snap" in
  let write_source output =
    let channel = open_out_bin source_name in
    Fun.protect
      ~finally:(fun () -> close_out_noerr channel)
      (fun () ->
        output_string channel
          ("def main() -> unit:\n    print(\"x\")\n    print("
         ^ string_of_int output ^ ")"))
  in
  let run mode =
    let log = Filename.temp_file "pia-snapshot-test" ".log" in
    let status =
      Sys.command
        (Filename.quote executable ^ " test " ^ Filename.quote source_name ^ " "
       ^ mode ^ " > " ^ Filename.quote log ^ " 2>&1")
    in
    if Sys.file_exists log then Sys.remove log;
    status
  in
  write_source 1;
  check "pia test snapshot creates"
    (run "--snapshot" = 0 && Sys.file_exists snapshot_name);
  check "pia test snapshot verifies" (run "--snapshot" = 0);
  write_source 2;
  check "pia test snapshot rejects mismatch" (run "--snapshot" <> 0);
  check "pia test snapshot updates"
    (run "--update-snapshots" = 0 && run "--snapshot" = 0);
  check "pia test snapshot cleans generated test artifacts"
    ((not (Sys.file_exists (Filename.concat directory "sample_test.exe")))
    && (not (Sys.file_exists (Filename.concat directory "sample_test.exe.c")))
    && (not
          (Sys.file_exists (Filename.concat directory "sample_test.build.log")))
    && not (Sys.file_exists (Filename.concat directory "sample_test.test.log"))
    )

let test_formatter () =
  let source = "def main() -> unit:\r\n\r\n\n\tprint(\"x\")   \n\n\n" in
  let expected = "def main() -> unit:\n\n    print(\"x\")\n" in
  check_string
    "formatter normalizes blank space trailing space tabs final newline"
    expected
    (Pia.Pia_format.format_source source);
  let once = Pia.Pia_format.format_source source in
  check_string "formatter idempotent" once (Pia.Pia_format.format_source once);
  check_string "formatter empty source" ""
    (Pia.Pia_format.format_source " \n\n")

let test_cli_tools () =
  let project_root =
    match Sys.getenv_opt "DUNE_SOURCEROOT" with
    | Some root -> root
    | None -> Sys.getcwd ()
  in
  let executable = Filename.concat project_root "_build/default/bin/main.exe" in
  let read_file path =
    try
      let channel = open_in_bin path in
      let contents =
        Fun.protect
          ~finally:(fun () -> close_in_noerr channel)
          (fun () -> really_input_string channel (in_channel_length channel))
      in
      Ok contents
    with Sys_error message -> Error message
  in
  let remove_if_exists path =
    if Sys.file_exists path then try Sys.remove path with Sys_error _ -> ()
  in
  let command args output =
    let log = Filename.temp_file "pia-cli-tool" ".log" in
    let status =
      Sys.command
        (Filename.quote executable ^ " " ^ args ^ " > " ^ Filename.quote log
       ^ " 2>&1")
    in
    let contents =
      match read_file log with Ok contents -> contents | Error _ -> ""
    in
    remove_if_exists log;
    let _ = output in
    (status, contents)
  in
  let directory = Filename.temp_file "pia-cli-tools" ".tmp" in
  Sys.remove directory;
  let source_name = Filename.concat directory "messy.pia" in
  let run_source = Filename.concat directory "run.pia" in
  let _ = directory in
  Sys.mkdir directory 0o700;
  let write path contents =
    let channel = open_out_bin path in
    Fun.protect
      ~finally:(fun () -> close_out_noerr channel)
      (fun () -> output_string channel contents)
  in
  write source_name "def main() -> unit:   \n\n\n    print(\"x\")\n\n\n";
  let fmt_status, _ =
    command ("fmt --write " ^ Filename.quote source_name) ""
  in
  check "pia fmt --write status" (fmt_status = 0);
  let formatted =
    match read_file source_name with Ok contents -> contents | Error _ -> ""
  in
  check "pia fmt rewrites source"
    ((not (String.ends_with ~suffix:"\n\n\n" formatted))
    && not (String.ends_with ~suffix:"   \n" formatted));
  let check_status, _ =
    command ("fmt --check " ^ Filename.quote source_name) ""
  in
  check "pia fmt --check accepts formatted" (check_status = 0);
  write run_source "def main() -> unit:\n    print(\"x\")\n";
  let doc_status, doc_output =
    command ("doc " ^ Filename.quote run_source) ""
  in
  check "pia doc status" (doc_status = 0);
  check "pia doc checked contract markdown"
    (string_contains doc_output "# run"
    && string_contains doc_output "```json"
    && string_contains doc_output "\"schema_version\":\"0.1\"");
  let explain_status, explain_output = command "explain E_TYPE_MISMATCH" "" in
  check "pia explain"
    (explain_status = 0 && string_contains explain_output "E_TYPE_MISMATCH");
  let project = Filename.temp_file "pia-new-project" ".tmp" in
  Sys.remove project;
  let new_status, _ = command ("new " ^ Filename.quote project) "" in
  let generated_main = Filename.concat project "main.pia" in
  check "pia new scaffolds project"
    (new_status = 0 && Sys.file_exists generated_main);
  let new_run_status, new_run_output =
    command ("run " ^ Filename.quote generated_main) ""
  in
  check "pia new generated program runs"
    (new_run_status = 0 && string_contains new_run_output "hello, pia");
  List.iter
    (fun name ->
      let path = Filename.concat project name in
      if Sys.file_exists path then Sys.remove path else write path "artifact")
    [
      "main.exe";
      "main.exe.c";
      "main.build.log";
      "main.test.log";
      "main.piai";
      "main.test";
    ];
  let clean_status, _ = command ("clean " ^ Filename.quote project) "" in
  check "pia clean removes generated artifacts preserves source"
    (clean_status = 0
    && Sys.file_exists generated_main
    && (not (Sys.file_exists (Filename.concat project "main.exe")))
    && (not (Sys.file_exists (Filename.concat project "main.exe.c")))
    && (not (Sys.file_exists (Filename.concat project "main.build.log")))
    && (not (Sys.file_exists (Filename.concat project "main.test.log")))
    && (not (Sys.file_exists (Filename.concat project "main.piai")))
    && not (Sys.file_exists (Filename.concat project "main.test")));
  let watch_status, watch_output =
    command ("watch " ^ Filename.quote run_source ^ " check --once") ""
  in
  check "pia watch runs check once"
    (watch_status = 0 && string_contains watch_output "ok");
  let repl_input = Filename.temp_file "pia-repl-input" ".txt" in
  let repl_output = Filename.temp_file "pia-repl-output" ".txt" in
  write repl_input "1 + 1\n\"x\"\n";
  let repl_status =
    Sys.command
      (Filename.quote executable ^ " repl < " ^ Filename.quote repl_input
     ^ " > " ^ Filename.quote repl_output ^ " 2>&1")
  in
  let repl_contents =
    match read_file repl_output with Ok contents -> contents | Error _ -> ""
  in
  remove_if_exists repl_input;
  remove_if_exists repl_output;
  check "pia repl evaluates checked expressions"
    (repl_status = 0
    && string_contains repl_contents "2"
    && string_contains repl_contents "x")

let test_generic_stdlib () =
  check_ok "shipped generic std_option std_result std_list APIs"
    {pia|
from std_list import map, filter, reverse, append, flatten, take, drop, zip, contains, find
from std_option import unwrap_or, map as option_map
from std_result import map as result_map, map_err, unwrap_or as result_unwrap

def inc(value: int) -> int:
    return value + 1

def inc_str(value: int) -> str:
    return to_str(value + 1)

def main() -> unit:
    let numbers = [1, 2, 3]
    print(map(inc, numbers))
    print(map(inc_str, numbers))
    print(filter(fn(value: int): value > 1, numbers))
    print(reverse(numbers))
    print(append(numbers, [4]))
    print(flatten([[1], [2, 3]]))
    print(take(numbers, 2))
    print(drop(numbers, 1))
    print(zip(numbers, ["a", "b"]))
    print(contains(numbers, 2))
    print(unwrap_or(find(fn(value: int): value > 1, numbers), 0))
    print(unwrap_or(option_map(inc, Some(1)), 0))
    print(result_unwrap(result_map(inc, Ok(1)), 0))
    print(result_unwrap(map_err(fn(value: str): value + "!", Err("x")), Ok(0)))
|pia}

let test_stdlib_libraries () =
  let directory = Filename.temp_file "pia-stdlib" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "main.pia" in
  let source =
    {pia|
from std_list import map, filter, range, sum, find, zip, max_value
from std_string import pad_left, truncate, words, repeat, center
from std_math import clamp, gcd, pow, factorial
from std_option import unwrap_or
from std_result import map as result_map, unwrap_or as result_unwrap

def inc(x: int) -> int:
    return x + 1

def positive(x: int) -> bool:
    return x > 0

def main() -> unit:
    let values = map(inc, range(0, 5))
    print(values)
    print(sum(values))
    print(unwrap_or(find(positive, values), -1))
    print(unwrap_or(max_value(values), -1))
    print(pad_left("7", 3, "0"))
    print(center("x", 5, "-"))
    print(truncate("hello world", 8))
    print(words("hello pia world"))
    print(repeat("ab", 3))
    print(clamp(99, 0, 10))
    print(gcd(84, 30))
    print(pow(2, 8))
    print(factorial(5))
    print(result_unwrap(result_map(inc, Ok(1)), 0))
|pia}
  in
  match
    Pia.build_source ~source_name ~contents:source
      ~options:Pia.Driver.default_options ()
  with
  | Error diagnostics ->
      check "stdlib libraries build" false;
      prerr_endline (Diagnostic.render_all diagnostics)
  | Ok artifact ->
      let log_path = artifact ^ ".test.log" in
      let status =
        Sys.command
          (Filename.quote artifact ^ " > " ^ Filename.quote log_path ^ " 2>&1")
      in
      let output =
        let channel = open_in_bin log_path in
        Fun.protect
          ~finally:(fun () -> close_in_noerr channel)
          (fun () -> really_input_string channel (in_channel_length channel))
      in
      check "stdlib libraries build" (Sys.file_exists artifact);
      check "stdlib libraries run" (status = 0);
      check_string "stdlib libraries output"
        (String.concat "\n"
           [
             "[1, 2, 3, 4, 5]";
             "15";
             "1";
             "5";
             "007";
             "--x--";
             "hello...";
             "[hello, pia, world]";
             "ababab";
             "10";
             "6";
             "256";
             "120";
             "2";
             "";
           ])
        output;
      if status <> 0 then prerr_endline output

let test_local_module_precedence () =
  let directory = Filename.temp_file "pia-stdlib-local" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let write_file path contents =
    let channel = open_out_bin path in
    Fun.protect
      ~finally:(fun () -> close_out_noerr channel)
      (fun () -> output_string channel contents)
  in
  write_file
    (Filename.concat directory "std_list.pia")
    "#[expose: sum]\n\ndef sum(items: list[int]) -> int:\n    return 99\n";
  let source_name = Filename.concat directory "main.pia" in
  let log_path = directory ^ "/local.log" in
  let source =
    "from std_list import sum\n\ndef main() -> unit:\n    print(sum([1]))"
  in
  match
    Pia.build_source ~source_name ~contents:source
      ~options:Pia.Driver.default_options ()
  with
  | Error diagnostics ->
      check "local modules shadow shipped stdlib" false;
      prerr_endline (Diagnostic.render_all diagnostics)
  | Ok artifact ->
      let status =
        Sys.command
          (Filename.quote artifact ^ " > " ^ Filename.quote log_path ^ " 2>&1")
      in
      let output =
        let channel = open_in_bin log_path in
        Fun.protect
          ~finally:(fun () -> close_in_noerr channel)
          (fun () -> really_input_string channel (in_channel_length channel))
      in
      check "local modules shadow shipped stdlib" (status = 0 && output = "99\n")

let test_bare_none () =
  check_ok "bare None construction"
    "def main() -> unit:\n\
    \    let value = None\n\
    \    match value:\n\
    \        case None:\n\
    \            unit\n\
    \        case Some(_):\n\
    \            unit"

let () =
  test_span ();
  test_source_file ();
  test_diagnostic ();
  test_diagnostic_json ();
  test_pipeline ();
  test_check_types ();
  test_typed_hir_propagation ();
  test_synthetic_type_coverage ();
  test_expression_type_reentrancy ();
  test_complex_monomorphization ();
  test_runtime_extraction ();
  test_result_ext ();
  test_reserved ();
  test_ast ();
  test_sha256 ();
  test_core_language ();
  test_conditional_expression ();
  test_declassify_named_arguments ();
  test_language_extensions ();
  test_named_payload_matching ();
  test_first_class_functions ();
  test_string_builtins ();
  test_type_aliases ();
  test_index_assignment ();
  test_full_or_patterns ();
  test_recursive_exhaustiveness ();
  test_rest_patterns ();
  test_nested_field_assignment ();
  test_opaque ();
  test_generic_exceptions ();
  test_try_exceptions ();
  test_errdefer ();
  test_finally ();
  test_rejections ();
  test_cross_module ();
  test_contract ();
  test_test_snapshots ();
  test_formatter ();
  test_cli_tools ();
  test_c_backend ();
  test_extended_c_backend ();
  test_generic_stdlib ();
  test_stdlib_libraries ();
  test_local_module_precedence ();
  test_bare_none ();
  test_checked_integer_arithmetic ();
  test_int64_and_checked_conversion ();
  test_user_defined_generics ();
  test_generic_records_enums ();
  test_user_defined_generic_c_backend ();
  test_generic_record_enum_c_backend ();
  test_user_defined_generic_contract ();
  test_generic_record_enum_contract ();
  test_closures ();
  test_num_constraint ();
  test_where_clauses ();
  test_where_c_backend ();
  test_user_defined_trait_constraints ();
  test_user_defined_trait_c_backend ();
  test_container_trait_type_arguments ();
  test_container_trait_c_backend ();
  test_checked_kind_runtime_dictionaries ();
  test_checked_associated_types ();
  test_checked_associated_types_c_backend ();
  test_checked_associated_types_runtime_dictionaries ();
  test_clone_constraint ();
  test_clone_c_backend ();
  test_show_constraint ();
  test_show_c_backend ();
  test_eq_constraint ();
  test_ordered_constraint ();
  test_named_fn_calls ();
  test_named_fn_calls_rejections ();
  test_named_fn_contract ();
  test_named_fn_type_rendering ();
  test_optional_fn_params ();
  test_optional_fn_rejections ();
  test_optional_fn_contract ();
  test_first_class_constructors_builtins ();
  test_partial_application ();
  test_closure_c_backend ();
  test_closures_in_generic_functions ();
  test_closure_environment_equality ();
  test_nested_modules ();
  test_nested_module_exposure_rejection ();
  test_nested_module_contract ();
  test_nested_module_c_backend ();
  match !failures with
  | [] -> print_endline "all tests passed"
  | names ->
      Printf.eprintf "%d test(s) failed\n" (List.length names);
      List.iter (Printf.eprintf "  %s\n") (List.rev names);
      exit 1
