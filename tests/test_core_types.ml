module Diagnostic = Pia.Diagnostic
module Source_file = Pia.Source_file
module Span = Pia.Span
open Harness

let snippet_options =
  { Pia.Driver.default_options with Pia__Check_session.strict = false }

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
  let source =
    {pia|from std_io import print

exception Boom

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
    match
      Pia__Loader.check_source_stage ~source_name:"test.pia" ~contents:source
        ~options:
          {
            Pia__Check_session.release = false;
            strict = false;
            unseal = [];
            no_expose_all = false;
            emit_object = false;
            trust_roots = [];
            trust_revocations = [];
            sign_key_path = None;
            cache_enabled = false;
            cache_dir = None;
            debug_hooks = false;
            extra_c_files = [];
          }
    with
    | Ok checked -> Some checked
    | Error _ -> None
  in
  match checked with
  | None -> check "typed HIR propagation source checks" false
  | Some checked_result -> (
      let functions =
        List.concat_map
          (fun (module_ : Pia__Checker.checked_module) ->
            module_.Pia__Checker.checked_functions)
          checked_result.Pia__Checker.modules
      in
      let probe =
        List.find_opt
          (fun (func : Pia__Checker.checked_function) ->
            String.ends_with ~suffix:"probe"
              func.Pia__Checker.checked_function_info
                .Pia__Check_registry.func_qualified_name)
          functions
      in
      match probe with
      | None -> check "typed HIR propagation finds probe function" false
      | Some probe_function -> (
          let hir_body =
            probe_function.Pia__Checker.checked_function_body_hir
          in
          let mir_body = Pia__Mir_mono.lower_block hir_body in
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
            | Pia__Mir_types.Let let_decl :: _ ->
                type_name_of
                  let_decl.Pia__Mir_types.let_value.Pia__Mir_types.type_
            | _ -> "<missing>"
          in
          check_string "typed MIR closure expression type"
            "(amount: int) -> int" mir_closure_type;
          let mir_match_scrutinee_type =
            match mir_body with
            | _ :: Pia__Mir_types.Return (Some try_expression, _) :: _ -> (
                match try_expression.Pia__Mir_types.node with
                | Pia__Mir_types.TryFinally (try_body, _, _) -> (
                    match try_body with
                    | [ Pia__Mir_types.Expr match_expression ] -> (
                        match match_expression.Pia__Mir_types.node with
                        | Pia__Mir_types.Match (scrutinee, _) ->
                            type_name_of scrutinee.Pia__Mir_types.type_
                        | _ -> "<missing>")
                    | _ -> "<missing>")
                | _ -> "<missing>")
            | _ -> "<missing>"
          in
          check_string "typed MIR match scrutinee type" "int"
            mir_match_scrutinee_type;
          let generic_checked =
            match
              Pia__Loader.check_source_stage ~source_name:"test.pia"
                ~contents:
                  {pia|from std_io import print


def identity[T](value: T) -> T:
    return value

def main() -> unit:
    print(identity(1))
    print(identity("x"))
|pia}
                ~options:
                  {
                    Pia__Check_session.release = false;
                    strict = false;
                    unseal = [];
                    no_expose_all = false;
                    emit_object = false;
                    trust_roots = [];
                    trust_revocations = [];
                    sign_key_path = None;
                    cache_enabled = false;
                    cache_dir = None;
                    debug_hooks = false;
                    extra_c_files = [];
                  }
            with
            | Ok checked -> Some checked
            | Error _ -> None
          in
          match generic_checked with
          | None -> check "generic monomorphization keys source checks" false
          | Some generic_result -> (
              let generic_functions =
                List.concat_map
                  (fun (module_ : Pia__Checker.checked_module) ->
                    module_.Pia__Checker.checked_functions)
                  generic_result.Pia__Checker.modules
              in
              let generic_main =
                List.find_opt
                  (fun (func : Pia__Checker.checked_function) ->
                    String.ends_with ~suffix:"main"
                      func.Pia__Checker.checked_function_info
                        .Pia__Check_registry.func_qualified_name)
                  generic_functions
              in
              match generic_main with
              | None -> check "generic monomorphization keys finds main" false
              | Some generic_function -> (
                  let generic_mir_body =
                    Pia__Mir_mono.lower_block
                      generic_function.Pia__Checker.checked_function_body_hir
                  in
                  check_string
                    "generic monomorphization keys from typed MIR calls"
                    "int|str"
                    (String.concat "|"
                       (Pia__Mir_mono.monomorphization_keys generic_mir_body));
                  check "generic MIR erasure empties monomorphization keys"
                    (Pia__Mir_mono.monomorphization_keys
                       (Pia__Mir_erase.erase_block_types generic_mir_body)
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
                    "from std_io import print\n\n\
                     def identity[T](value: T) -> T:\n\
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
                      ~contents:clone_source ~options:snippet_options ()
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
  let module Hir = Pia__Hir in
  let rec count_missing_expression (expression : Hir.expression) =
    let kind =
      match expression.Hir.node with
      | Hir.Literal _ -> "Literal"
      | Hir.Variable name -> "Variable:" ^ name
      | Hir.Constructor name -> "Constructor:" ^ name
      | Hir.ConstructorValue _ -> "ConstructorValue"
      | Hir.List _ -> "List"
      | Hir.MapLiteral _ -> "MapLiteral"
      | Hir.SetLiteral _ -> "SetLiteral"
      | Hir.ArrayLiteral _ -> "ArrayLiteral"
      | Hir.Tuple _ -> "Tuple"
      | Hir.Call _ -> "Call"
      | Hir.CallIndirect _ -> "CallIndirect"
      | Hir.Closure _ -> "Closure"
      | Hir.Field _ -> "Field"
      | Hir.Binary _ -> "Binary"
      | Hir.Unary _ -> "Unary"
      | Hir.Conditional _ -> "Conditional"
      | Hir.Match _ -> "Match"
      | Hir.Raise _ -> "Raise"
      | Hir.Try _ -> "Try"
      | Hir.TryFinally _ -> "TryFinally"
      | Hir.FString _ -> "FString"
      | Hir.Index _ -> "Index"
    in
    let self = if expression.Hir.type_ = None then [ kind ] else [] in
    let children =
      match expression.Hir.node with
      | Hir.Literal _ | Hir.Variable _ | Hir.Constructor _
      | Hir.ConstructorValue _ ->
          []
      | Hir.List items
      | Hir.Tuple items
      | Hir.SetLiteral items
      | Hir.ArrayLiteral items ->
          List.fold_left
            (fun total item -> total @ count_missing_expression item)
            [] items
      | Hir.MapLiteral entries ->
          List.fold_left
            (fun total (k, v) ->
              total @ count_missing_expression k @ count_missing_expression v)
            [] entries
      | Hir.Call (callee, arguments) | Hir.CallIndirect (callee, arguments) ->
          count_missing_expression callee
          @ List.fold_left
              (fun total (argument : Hir.argument) ->
                total @ count_missing_expression argument.Hir.value)
              [] arguments
      | Hir.Closure closure ->
          List.fold_left
            (fun total (_, _, default) ->
              total
              @
              match default with
              | None -> []
              | Some default -> count_missing_expression default)
            [] closure.Hir.closure_params
          @ count_missing_block closure.Hir.closure_body
      | Hir.Field (record, _) -> count_missing_expression record
      | Hir.Binary (_, left, right) ->
          count_missing_expression left @ count_missing_expression right
      | Hir.Unary (_, operand) -> count_missing_expression operand
      | Hir.Conditional (condition, then_value, else_value) ->
          count_missing_expression condition
          @ count_missing_expression then_value
          @ count_missing_expression else_value
      | Hir.Match (scrutinee, cases) ->
          count_missing_expression scrutinee
          @ List.fold_left
              (fun total case -> total @ count_missing_case case)
              [] cases
      | Hir.Raise value -> count_missing_expression value
      | Hir.Try (body, cases) ->
          count_missing_block body
          @ List.fold_left
              (fun total case -> total @ count_missing_case case)
              [] cases
      | Hir.TryFinally (body, cases, finalizer) ->
          count_missing_block body
          @ List.fold_left
              (fun total case -> total @ count_missing_case case)
              [] cases
          @ count_missing_block finalizer
      | Hir.FString parts ->
          List.fold_left
            (fun total part ->
              total
              @
              match part with
              | Hir.FLiteral _ -> []
              | Hir.FExpression expression ->
                  count_missing_expression expression)
            [] parts
      | Hir.Index (collection, index) ->
          count_missing_expression collection @ count_missing_expression index
    in
    self @ children
  and count_missing_case (case : Hir.case) =
    (match case.Hir.guard with
    | None -> []
    | Some guard -> count_missing_expression guard)
    @ count_missing_block case.Hir.body
  and count_missing_statement (statement : Hir.statement) =
    match statement with
    | Hir.Expr expression -> count_missing_expression expression
    | Hir.Let let_decl -> count_missing_expression let_decl.Hir.let_value
    | Hir.Assign (_, value, _)
    | Hir.FieldAssign (_, _, value, _)
    | Hir.NestedFieldAssign (_, _, value, _) ->
        count_missing_expression value
    | Hir.IndexAssign (_, index, value, _) ->
        count_missing_expression index @ count_missing_expression value
    | Hir.Return (value, _) -> (
        match value with
        | None -> []
        | Some value -> count_missing_expression value)
    | Hir.If if_stmt -> (
        count_missing_expression if_stmt.Hir.condition
        @ count_missing_block if_stmt.Hir.then_body
        @ List.fold_left
            (fun total (condition, body) ->
              total
              @ count_missing_expression condition
              @ count_missing_block body)
            [] if_stmt.Hir.elifs
        @
        match if_stmt.Hir.else_body with
        | None -> []
        | Some body -> count_missing_block body)
    | Hir.While (condition, body, _) ->
        count_missing_expression condition @ count_missing_block body
    | Hir.For (_, collection, body, _) ->
        count_missing_expression collection @ count_missing_block body
    | Hir.With (_, body, _)
    | Hir.Borrow (_, _, _, body, _)
    | Hir.SpawnScope (body, _) ->
        count_missing_block body
    | Hir.Select (cases, _) ->
        List.concat_map
          (fun (case : Hir.select_case) ->
            (match case.Hir.select_expr with
            | Some expr -> count_missing_expression expr
            | None -> [])
            @ count_missing_block case.Hir.select_body)
          cases
    | Hir.Errdefer body -> count_missing_block body
    | Hir.Break | Hir.Continue -> []
  and count_missing_block statements =
    List.fold_left
      (fun total statement -> total @ count_missing_statement statement)
      [] statements
  in
  let source =
    {pia|from std_io import print

exception Boom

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
    match
      Pia__Loader.check_source_stage ~source_name:"test.pia" ~contents:source
        ~options:
          {
            Pia__Check_session.release = false;
            strict = false;
            unseal = [];
            no_expose_all = false;
            emit_object = false;
            trust_roots = [];
            trust_revocations = [];
            sign_key_path = None;
            cache_enabled = false;
            cache_dir = None;
            debug_hooks = false;
            extra_c_files = [];
          }
    with
    | Ok checked -> Some checked
    | Error _ -> None
  in
  match checked with
  | None -> check "typed Hir type coverage source checks" false
  | Some checked_result ->
      let missing =
        List.fold_left
          (fun total (module_ : Pia__Checker.checked_module) ->
            total
            @ List.fold_left
                (fun total (func : Pia__Checker.checked_function) ->
                  total
                  @ count_missing_block
                      func.Pia__Checker.checked_function_body_hir)
                [] module_.Pia__Checker.checked_functions
            @ List.fold_left
                (fun total (value : Pia__Checker.checked_value) ->
                  total
                  @ count_missing_expression
                      value.Pia__Checker.checked_value_hir)
                [] module_.Pia__Checker.checked_values)
          [] checked_result.Pia__Checker.modules
      in
      check_string "typed Hir expression type coverage" "0"
        (match missing with [] -> "0" | labels -> String.concat "," labels)

let test_typed_hir_interleaved_isolation () =
  let module Hir = Pia__Hir in
  let options =
    {
      Pia__Check_session.release = false;
      strict = false;
      unseal = [];
      no_expose_all = false;
      emit_object = false;
      trust_roots = [];
      trust_revocations = [];
      sign_key_path = None;
      cache_enabled = false;
      cache_dir = None;
      debug_hooks = false;
      extra_c_files = [];
    }
  in
  let check contents =
    match
      Pia__Loader.check_source_stage ~source_name:"test.pia" ~contents ~options
    with
    | Ok checked -> Some checked
    | Error _ -> None
  in
  let source_a =
    {pia|from std_io import print

def probe(value: int) -> int:
    let f = fn(amount: int) -> int:
        return value + amount
    return f(1)

def main() -> unit:
    print(probe(0))
|pia}
  in
  let source_b =
    {pia|from std_io import print

def probe(value: str) -> str:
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
            (fun (module_ : Pia__Checker.checked_module) ->
              module_.Pia__Checker.checked_functions)
            result.Pia__Checker.modules
        in
        let probe =
          List.find_opt
            (fun (func : Pia__Checker.checked_function) ->
              String.ends_with ~suffix:"probe"
                func.Pia__Checker.checked_function_info
                  .Pia__Check_registry.func_qualified_name)
            functions
        in
        match probe with
        | None -> "<missing>"
        | Some probe_function -> (
            match probe_function.Pia__Checker.checked_function_body_hir with
            | Hir.Let let_decl :: _ -> (
                match let_decl.Hir.let_value.Hir.type_ with
                | Some ty ->
                    Pia__Check_types.type_name (Pia__Check_types.prune ty)
                | None -> "<none>")
            | _ -> "<missing>"))
  in
  let checked_a = check source_a in
  let checked_b = check source_b in
  (* Both checked results retain their typed Hir after the second
     compilation: each compilation's types stay separate. *)
  check_string "typed Hir survives interleaved compilation (first)"
    "(amount: int) -> int"
    (closure_type_of checked_a);
  check_string "typed Hir survives interleaved compilation (second)"
    "(amount: str) -> str"
    (closure_type_of checked_b)

let test_complex_monomorphization () =
  let directory =
    Filename.concat (Filename.get_temp_dir_name ()) "pia-complex-mono-tests"
  in
  if not (Sys.file_exists directory) then Sys.mkdir directory 0o700;
  let source_path = Filename.concat directory "main.pia" in
  let source =
    {pia|from std_io import print

def first[T](items: list[T]) -> T:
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
      ~options:snippet_options ()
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
  let source =
    "from std_io import print\n\n\
     def main() -> unit:\n\
    \    print(\"hello, pia\")\n"
  in
  let channel = open_out_bin source_path in
  Fun.protect
    ~finally:(fun () -> close_out_noerr channel)
    (fun () -> output_string channel source);
  match
    Pia.build_source ~source_name:source_path ~contents:source
      ~options:snippet_options ()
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

let test_depth_limits () =
  (* Hostile nesting must become a diagnostic, not a stack overflow
     crashing the compiler/LSP (regression tests for the depth caps). *)
  let deep_parens =
    "def main() -> int:\n    return "
    ^ String.make 600 '(' ^ "1" ^ String.make 600 ')' ^ "\n"
  in
  expect_error "deep parenthesized expression rejected" "E_PARSE_TOO_DEEP"
    deep_parens;
  let deep_unary =
    (* Spaced minuses: "--" would start a line comment in Pia. *)
    "def main() -> int:\n    return "
    ^ String.concat "" (List.init 600 (fun _ -> "- ")) ^ "1\n"
  in
  expect_error "deep unary chain rejected" "E_PARSE_TOO_DEEP" deep_unary;
  let moderate =
    "def main() -> int:\n    return "
    ^ String.make 100 '(' ^ "1" ^ String.make 100 ')' ^ "\n"
  in
  check_ok "moderate nesting still parses" moderate;
  let deep_json = String.make 600 '[' ^ String.make 600 ']' in
  let json_rejected =
    try
      ignore (Pia.Json.parse deep_json);
      false
    with Pia.Json.Parse_error _ -> true
  in
  check "deep JSON nesting rejected" json_rejected;
  let shallow_json_rejected =
    try
      ignore (Pia.Json.parse "[[1,2],[3]]");
      false
    with Pia.Json.Parse_error _ -> true
  in
  check "shallow JSON still parses" (not shallow_json_rejected)

let test_sha256 () =
  check_string "sha256 known vector"
    "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
    (Pia__Sha256.sha256_hex "abc")

let () =
  Harness.finish
    [
      test_span;
      test_source_file;
      test_diagnostic;
      test_diagnostic_json;
      test_check_types;
      test_typed_hir_propagation;
      test_synthetic_type_coverage;
      test_typed_hir_interleaved_isolation;
      test_complex_monomorphization;
      test_runtime_extraction;
      test_ast;
      test_depth_limits;
      test_sha256;
    ]
