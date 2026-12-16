type requirements = { caps : string list; effects : string list }

let empty = { caps = []; effects = [] }
let merge_unique left right = List.sort_uniq String.compare (left @ right)

let add_cap requirements cap =
  { requirements with caps = merge_unique requirements.caps [ cap ] }

let add_effect requirements effect =
  { requirements with effects = merge_unique requirements.effects [ effect ] }

let subset required allowed =
  List.for_all (fun item -> List.mem item allowed) required

let rec scan_expression requirements expression =
  match expression with
  | Ast.Literal _ | Ast.Variable _ | Ast.Constructor _ | Ast.ConstructorValue _
    ->
      requirements
  | Ast.List items | Ast.Tuple items | Ast.SetLiteral items
  | Ast.ArrayLiteral items ->
      List.fold_left scan_expression requirements items
  | Ast.MapLiteral entries ->
      List.fold_left
        (fun requirements (k, v) ->
          scan_expression (scan_expression requirements k) v)
        requirements entries
  | Ast.Call (callee, arguments) ->
      let requirements = scan_call requirements callee in
      List.fold_left
        (fun requirements (argument : Ast.argument) ->
          scan_expression requirements argument.value)
        requirements arguments
  | Ast.CallIndirect (callee, arguments) ->
      let requirements = scan_expression requirements callee in
      List.fold_left
        (fun requirements (argument : Ast.argument) ->
          scan_expression requirements argument.value)
        requirements arguments
  | Ast.Closure closure -> scan_block requirements closure.closure_body
  | Ast.Field (record, _) -> scan_expression requirements record
  | Ast.Binary (_, left, right) ->
      let requirements = scan_expression requirements left in
      scan_expression requirements right
  | Ast.Unary (_, operand) -> scan_expression requirements operand
  | Ast.Conditional (condition, then_value, else_value) ->
      let requirements = scan_expression requirements condition in
      let requirements = scan_expression requirements then_value in
      scan_expression requirements else_value
  | Ast.Match (scrutinee, cases) ->
      let requirements = scan_expression requirements scrutinee in
      List.fold_left
        (fun requirements (case : Ast.case) ->
          let requirements =
            match case.guard with
            | None -> requirements
            | Some guard -> scan_expression requirements guard
          in
          scan_block requirements case.body)
        requirements cases
  | Ast.Raise exception_ ->
      let requirements = scan_expression requirements exception_ in
      add_effect requirements "fail"
  | Ast.Try (body, cases) ->
      let requirements = scan_block requirements body in
      List.fold_left
        (fun requirements (case : Ast.case) ->
          let requirements =
            match case.guard with
            | None -> requirements
            | Some guard -> scan_expression requirements guard
          in
          scan_block requirements case.body)
        requirements cases
  | Ast.TryFinally (body, cases, finalizer) ->
      let requirements = scan_block requirements body in
      let requirements =
        List.fold_left
          (fun requirements (case : Ast.case) ->
            let requirements =
              match case.guard with
              | None -> requirements
              | Some guard -> scan_expression requirements guard
            in
            scan_block requirements case.body)
          requirements cases
      in
      scan_block requirements finalizer
  | Ast.FString parts ->
      List.fold_left
        (fun requirements part ->
          match part with
          | Ast.FLiteral _ -> requirements
          | Ast.FExpression expression ->
              scan_expression requirements expression)
        requirements parts
  | Ast.Index (collection, index) ->
      let requirements = scan_expression requirements collection in
      scan_expression requirements index

and scan_call requirements callee =
  match callee with
  | Ast.Variable name | Ast.Constructor name -> (
      match name with
      | "__print" | "__secure_log" | "__read_line" ->
          add_effect requirements "stdio" |> fun requirements ->
          add_cap requirements "stdio"
      | "__read_file" | "__write_file" ->
          add_effect requirements "fs" |> fun requirements ->
          add_cap requirements "fs"
      | "__get_env" ->
          add_effect requirements "env" |> fun requirements ->
          add_cap requirements "env"
      | "__now" ->
          add_effect requirements "time" |> fun requirements ->
          add_cap requirements "time"
      | "__random_int" ->
          add_effect requirements "rng" |> fun requirements ->
          add_cap requirements "rng"
      | "spawn" | "block_on" | "spawn_value" | "await" | "channel"
      | "send" | "recv" | "recv_blocking" | "close" | "cancel" ->
          add_effect requirements "spawn" |> fun requirements ->
          add_cap requirements "spawn"
      | "panic" -> add_effect requirements "fail"
      | "assert" -> add_effect requirements "fail"
      | _ -> if String.contains name ':' then requirements else requirements)
  | _ -> scan_expression requirements callee

and scan_block requirements statements =
  List.fold_left scan_statement requirements statements

and scan_statement requirements statement =
  match statement with
  | Ast.Expr expression -> scan_expression requirements expression
  | Ast.Let let_decl -> scan_expression requirements let_decl.let_value
  | Ast.Assign (_, value, _) -> scan_expression requirements value
  | Ast.FieldAssign (_, _, value, _) -> scan_expression requirements value
  | Ast.NestedFieldAssign (_, _, value, _) -> scan_expression requirements value
  | Ast.IndexAssign (_, index, value, _) ->
      let requirements = scan_expression requirements index in
      scan_expression requirements value
  | Ast.Return (value, _) -> (
      match value with
      | None -> requirements
      | Some value -> scan_expression requirements value)
  | Ast.If if_stmt -> (
      let requirements = scan_expression requirements if_stmt.condition in
      let requirements = scan_block requirements if_stmt.then_body in
      let requirements =
        List.fold_left
          (fun requirements (condition, body) ->
            scan_block (scan_expression requirements condition) body)
          requirements if_stmt.elifs
      in
      match if_stmt.else_body with
      | None -> requirements
      | Some body -> scan_block requirements body)
  | Ast.While (condition, body, _) ->
      let requirements = scan_expression requirements condition in
      scan_block requirements body
  | Ast.For (_, iterable, body, _) ->
      let requirements = scan_expression requirements iterable in
      scan_block requirements body
  | Ast.With (_, body, _) | Ast.Borrow (_, _, _, body, _)
  | Ast.SpawnScope (body, _) ->
      scan_block requirements body
  | Ast.Select (cases, _) ->
      List.fold_left
        (fun requirements (case : Ast.select_case) ->
          let requirements =
            match case.Ast.select_expr with
            | Some expr -> scan_expression requirements expr
            | None -> requirements
          in
          scan_block requirements case.Ast.select_body)
        requirements cases
  | Ast.Errdefer body -> scan_block requirements body

let called_functions_in_block statements =
  let rec scan_expression accumulated expression =
    match expression with
    | Ast.Literal _ | Ast.Variable _ | Ast.Constructor _
    | Ast.ConstructorValue _ ->
        accumulated
    | Ast.List items | Ast.Tuple items | Ast.SetLiteral items
    | Ast.ArrayLiteral items ->
        List.fold_left scan_expression accumulated items
    | Ast.MapLiteral entries ->
        List.fold_left
          (fun accumulated (k, v) ->
            scan_expression (scan_expression accumulated k) v)
          accumulated entries
    | Ast.Call (Ast.Variable name, arguments) ->
        let accumulated =
          if String.contains name ':' then name :: accumulated else accumulated
        in
        List.fold_left
          (fun accumulated (argument : Ast.argument) ->
            scan_expression accumulated argument.value)
          accumulated arguments
    | Ast.Call (callee, arguments) ->
        let accumulated = scan_expression accumulated callee in
        List.fold_left
          (fun accumulated (argument : Ast.argument) ->
            scan_expression accumulated argument.value)
          accumulated arguments
    | Ast.CallIndirect (callee, arguments) ->
        let accumulated = scan_expression accumulated callee in
        List.fold_left
          (fun accumulated (argument : Ast.argument) ->
            scan_expression accumulated argument.value)
          accumulated arguments
    | Ast.Closure closure -> scan_block accumulated closure.closure_body
    | Ast.Field (record, _) -> scan_expression accumulated record
    | Ast.Binary (_, left, right) ->
        let accumulated = scan_expression accumulated left in
        scan_expression accumulated right
    | Ast.Unary (_, operand) -> scan_expression accumulated operand
    | Ast.Conditional (condition, then_value, else_value) ->
        let accumulated = scan_expression accumulated condition in
        let accumulated = scan_expression accumulated then_value in
        scan_expression accumulated else_value
    | Ast.Match (scrutinee, cases) ->
        let accumulated = scan_expression accumulated scrutinee in
        List.fold_left
          (fun accumulated (case : Ast.case) ->
            let accumulated =
              match case.guard with
              | None -> accumulated
              | Some guard -> scan_expression accumulated guard
            in
            scan_block accumulated case.body)
          accumulated cases
    | Ast.Raise exception_ -> scan_expression accumulated exception_
    | Ast.Try (body, cases) ->
        let accumulated = scan_block accumulated body in
        List.fold_left
          (fun accumulated (case : Ast.case) ->
            let accumulated =
              match case.guard with
              | None -> accumulated
              | Some guard -> scan_expression accumulated guard
            in
            scan_block accumulated case.body)
          accumulated cases
    | Ast.TryFinally (body, cases, finalizer) ->
        let accumulated = scan_block accumulated body in
        let accumulated =
          List.fold_left
            (fun accumulated (case : Ast.case) ->
              let accumulated =
                match case.guard with
                | None -> accumulated
                | Some guard -> scan_expression accumulated guard
              in
              scan_block accumulated case.body)
            accumulated cases
        in
        scan_block accumulated finalizer
    | Ast.FString parts ->
        List.fold_left
          (fun accumulated part ->
            match part with
            | Ast.FExpression expression ->
                scan_expression accumulated expression
            | Ast.FLiteral _ -> accumulated)
          accumulated parts
    | Ast.Index (collection, index) ->
        let accumulated = scan_expression accumulated collection in
        scan_expression accumulated index
  and scan_block accumulated statements =
    List.fold_left
      (fun accumulated statement ->
        match statement with
        | Ast.Expr expression -> scan_expression accumulated expression
        | Ast.Let let_decl -> scan_expression accumulated let_decl.let_value
        | Ast.Assign (_, value, _) -> scan_expression accumulated value
        | Ast.FieldAssign (_, _, value, _) -> scan_expression accumulated value
        | Ast.NestedFieldAssign (_, _, value, _) ->
            scan_expression accumulated value
        | Ast.IndexAssign (_, index, value, _) ->
            let accumulated = scan_expression accumulated index in
            scan_expression accumulated value
        | Ast.Return (value, _) -> (
            match value with
            | None -> accumulated
            | Some value -> scan_expression accumulated value)
        | Ast.If if_stmt -> (
            let accumulated = scan_expression accumulated if_stmt.condition in
            let accumulated = scan_block accumulated if_stmt.then_body in
            let accumulated =
              List.fold_left
                (fun accumulated (condition, body) ->
                  scan_block (scan_expression accumulated condition) body)
                accumulated if_stmt.elifs
            in
            match if_stmt.else_body with
            | None -> accumulated
            | Some body -> scan_block accumulated body)
        | Ast.While (condition, body, _) ->
            let accumulated = scan_expression accumulated condition in
            scan_block accumulated body
        | Ast.For (_, iterable, body, _) ->
            let accumulated = scan_expression accumulated iterable in
            scan_block accumulated body
        | Ast.With (_, body, _) | Ast.Borrow (_, _, _, body, _)
        | Ast.SpawnScope (body, _) ->
            scan_block accumulated body
        | Ast.Select (cases, _) ->
            List.fold_left
              (fun accumulated (case : Ast.select_case) ->
                let accumulated =
                  match case.Ast.select_expr with
                  | Some expr -> scan_expression accumulated expr
                  | None -> accumulated
                in
                scan_block accumulated case.Ast.select_body)
              accumulated cases
        | Ast.Errdefer body -> scan_block accumulated body)
      accumulated statements
  in
  scan_block [] statements

let check ~registry (checked_modules : Checker.checked_module list) =
  let functions : (string, Checker.checked_function) Hashtbl.t =
    Hashtbl.create 64
  in
  List.iter
    (fun (checked_module : Checker.checked_module) ->
      List.iter
        (fun (checked_function : Checker.checked_function) ->
          let name =
            checked_function.Checker.checked_function_info
              .func_qualified_name
          in
          Hashtbl.replace functions name checked_function)
        checked_module.checked_functions)
    checked_modules;
  let inferred = Hashtbl.create 64 in
  Hashtbl.iter (fun name _ -> Hashtbl.replace inferred name empty) functions;
  let rec saturate () =
    let changed = ref false in
    Hashtbl.iter
      (fun name (checked_function : Checker.checked_function) ->
        let own = scan_block empty checked_function.checked_function_body in
        let called_names =
          called_functions_in_block checked_function.checked_function_body
        in
        let called_requirements =
          List.fold_left
            (fun accumulated called ->
              match Hashtbl.find_opt inferred called with
              | None -> accumulated
              | Some requirements ->
                  {
                    caps = merge_unique accumulated.caps requirements.caps;
                    effects =
                      merge_unique accumulated.effects requirements.effects;
                  })
            empty called_names
        in
        (* Body-less declarations (functions reconstructed from a .piai
           contract) carry their requirements only in explicit
           #[cap]/#[effect] attributes; seed those as the requirements
           when there is no body to scan. *)
        let declared =
          if checked_function.checked_function_body = [] then
            {
              caps =
                Option.value
                  ~default:[]
                  checked_function.Checker.checked_function_info
                    .func_caps;
              effects =
                Option.value
                  ~default:[]
                  checked_function.Checker.checked_function_info
                    .func_effects;
            }
          else empty
        in
        let next =
          {
            caps =
              merge_unique (merge_unique own.caps declared.caps)
                called_requirements.caps;
            effects =
              merge_unique (merge_unique own.effects declared.effects)
                called_requirements.effects;
          }
        in
        let current = Hashtbl.find inferred name in
        if current <> next then (
          Hashtbl.replace inferred name next;
          changed := true))
      functions;
    if !changed then saturate ()
  in
  saturate ();
  let module_info module_name =
    Hashtbl.find_opt registry.Check_registry.modules module_name
  in
  let func_info name = Hashtbl.find_opt registry.Check_registry.functions name in
  let caps_checked checked_module checked_function =
    let module_caps = checked_module.Checker.checked_module_caps in
    let function_caps =
      checked_function.Checker.checked_function_info.func_caps
    in
    let policies = checked_module.checked_module_policy in
    Option.is_some module_caps
    || Option.is_some function_caps
    || List.mem "no_ambient_capabilities" policies
  in
  let effects_checked checked_module checked_function =
    let module_effects = checked_module.Checker.checked_module_effects in
    let function_effects =
      checked_function.Checker.checked_function_info.func_effects
    in
    Option.is_some module_effects || Option.is_some function_effects
  in
  let caller_caps checked_module checked_function =
    match checked_function.Checker.checked_function_info.func_caps with
    | Some caps -> caps
    | None -> (
        match checked_module.Checker.checked_module_caps with
        | Some caps -> caps
        | None -> [])
  in
  let caller_effects checked_module checked_function =
    match checked_function.Checker.checked_function_info.func_effects with
    | Some effects -> effects
    | None -> (
        match checked_module.Checker.checked_module_effects with
        | Some effects -> effects
        | None -> [])
  in
  let required name =
    match Hashtbl.find_opt inferred name with
    | Some requirements -> requirements
    | None -> empty
  in
  let builtin_requirements name =
    match name with
    | "__print" | "__secure_log" | "__read_line" ->
        { caps = [ "stdio" ]; effects = [ "stdio" ] }
    | "__read_file" | "__write_file" ->
        { caps = [ "fs" ]; effects = [ "fs" ] }
    | "__get_env" -> { caps = [ "env" ]; effects = [ "env" ] }
    | "__now" -> { caps = [ "time" ]; effects = [ "time" ] }
    | "__random_int" -> { caps = [ "rng" ]; effects = [ "rng" ] }
    | "spawn" | "block_on" | "spawn_value" | "await" | "channel" | "send"
    | "recv" | "recv_blocking" | "close" | "cancel" ->
        { caps = [ "spawn" ]; effects = [ "spawn" ] }
    | "panic" | "assert" -> { caps = []; effects = [ "fail" ] }
    | _ -> empty
  in
  let check_call ~checked_module ~checked_function ~with_caps ~with_effects
      ~called_name ~span () =
    let called_requirements =
      let builtins = builtin_requirements called_name in
      if builtins <> empty then builtins else required called_name
    in
    let called_info = func_info called_name in
    let _ = called_info in
    if caps_checked checked_module checked_function then (
      let allowed =
        merge_unique (caller_caps checked_module checked_function) with_caps
      in
      let module_ceiling = checked_module.checked_module_caps in
      let _ = module_ceiling in
      if not (subset called_requirements.caps allowed) then
        Check_error.fail ~code:"E_CAP_MISSING_CALLER"
          ~message:
            ("caller capabilities " ^ String.concat ", " allowed
           ^ " do not cover required capabilities "
            ^ String.concat ", " called_requirements.caps
            ^ " for `" ^ called_name ^ "`")
          ?span
          ~hints:
            [
              "add `with ...`, add `#[cap(...)]`, or call a narrower exposed \
               wrapper";
            ]
          ();
      if effects_checked checked_module checked_function then
        let allowed =
          merge_unique
            (caller_effects checked_module checked_function)
            with_effects
        in
        if not (subset called_requirements.effects allowed) then
          Check_error.fail ~code:"E_EFFECT_MISSING_CALLER"
            ~message:
              ("caller effects " ^ String.concat ", " allowed
             ^ " do not cover required effects "
              ^ String.concat ", " called_requirements.effects
              ^ " for `" ^ called_name ^ "`")
            ?span
            ~hints:
              [
                "declare `#[effect(...)]`, enable module envelope, or \
                 encapsulate in a safe wrapper";
              ]
            ())
  in
  let rec check_expression checked_module checked_function with_caps expression
      =
    let recurse = check_expression checked_module checked_function with_caps in
    match expression with
    | Ast.Literal _ | Ast.Variable _ | Ast.Constructor _
    | Ast.ConstructorValue _ ->
        ()
    | Ast.List items | Ast.Tuple items | Ast.SetLiteral items
    | Ast.ArrayLiteral items ->
        List.iter recurse items
    | Ast.MapLiteral entries ->
        List.iter (fun (k, v) -> recurse k; recurse v) entries
    | Ast.Call (callee, arguments) ->
        (match callee with
        | Ast.Variable name when String.contains name ':' ->
            check_call ~checked_module ~checked_function ~with_caps
              ~with_effects:[] ~called_name:name ~span:None ()
        | Ast.Variable name
          when
            List.mem name
              [
                "__print";
                "__secure_log";
                "__read_line";
                "__read_file";
                "__write_file";
                "__get_env";
                "__now";
                "__random_int";
                "panic";
                "assert";
                "spawn";
                "block_on";
                "spawn_value";
                "await";
                "channel";
                "send";
                "recv";
                "recv_blocking";
                "close";
                "cancel";
              ] ->
            check_call ~checked_module ~checked_function ~with_caps
              ~with_effects:[] ~called_name:name ~span:None ()
        | _ -> recurse callee);
        List.iter
          (fun (argument : Ast.argument) -> recurse argument.value)
          arguments
    | Ast.CallIndirect (callee, arguments) ->
        recurse callee;
        List.iter
          (fun (argument : Ast.argument) -> recurse argument.value)
          arguments
    | Ast.Closure closure ->
        check_block checked_module checked_function with_caps
          closure.closure_body
    | Ast.Field (record, _) -> recurse record
    | Ast.Binary (_, left, right) ->
        recurse left;
        recurse right
    | Ast.Unary (_, operand) -> recurse operand
    | Ast.Conditional (condition, then_value, else_value) ->
        recurse condition;
        recurse then_value;
        recurse else_value
    | Ast.Match (scrutinee, cases) ->
        recurse scrutinee;
        List.iter
          (fun (case : Ast.case) ->
            (match case.guard with None -> () | Some guard -> recurse guard);
            check_block checked_module checked_function with_caps case.body)
          cases
    | Ast.Raise exception_ -> recurse exception_
    | Ast.Try (body, cases) ->
        check_block checked_module checked_function with_caps body;
        List.iter
          (fun (case : Ast.case) ->
            (match case.guard with None -> () | Some guard -> recurse guard);
            check_block checked_module checked_function with_caps case.body)
          cases
    | Ast.TryFinally (body, cases, finalizer) ->
        check_block checked_module checked_function with_caps body;
        List.iter
          (fun (case : Ast.case) ->
            (match case.guard with None -> () | Some guard -> recurse guard);
            check_block checked_module checked_function with_caps case.body)
          cases;
        check_block checked_module checked_function with_caps finalizer
    | Ast.FString parts ->
        List.iter
          (fun part ->
            match part with
            | Ast.FLiteral _ -> ()
            | Ast.FExpression expression -> recurse expression)
          parts
    | Ast.Index (collection, index) ->
        recurse collection;
        recurse index
  and check_block checked_module checked_function with_caps statements =
    match statements with
    | [] -> ()
    | statement :: rest ->
        check_statement checked_module checked_function with_caps statement;
        check_block checked_module checked_function with_caps rest
  and check_statement checked_module checked_function with_caps statement =
    match statement with
    | Ast.Expr expression ->
        check_expression checked_module checked_function with_caps expression
    | Ast.Let let_decl ->
        check_expression checked_module checked_function with_caps
          let_decl.let_value
    | Ast.Assign (_, value, _) ->
        check_expression checked_module checked_function with_caps value
    | Ast.FieldAssign (_, _, value, _) ->
        check_expression checked_module checked_function with_caps value
    | Ast.NestedFieldAssign (_, _, value, _) ->
        check_expression checked_module checked_function with_caps value
    | Ast.IndexAssign (_, index, value, _) ->
        check_expression checked_module checked_function with_caps index;
        check_expression checked_module checked_function with_caps value
    | Ast.Return (value, _) -> (
        match value with
        | None -> ()
        | Some value ->
            check_expression checked_module checked_function with_caps value)
    | Ast.If if_stmt -> (
        check_expression checked_module checked_function with_caps
          if_stmt.condition;
        check_block checked_module checked_function with_caps if_stmt.then_body;
        List.iter
          (fun (condition, body) ->
            check_expression checked_module checked_function with_caps condition;
            check_block checked_module checked_function with_caps body)
          if_stmt.elifs;
        match if_stmt.else_body with
        | None -> ()
        | Some body ->
            check_block checked_module checked_function with_caps body)
    | Ast.While (condition, body, _) ->
        check_expression checked_module checked_function with_caps condition;
        check_block checked_module checked_function with_caps body
    | Ast.For (_, iterable, body, _) ->
        check_expression checked_module checked_function with_caps iterable;
        check_block checked_module checked_function with_caps body
    | Ast.With (capabilities, body, _) ->
        let local = List.map (fun (name, _) -> name) capabilities in
        check_block checked_module checked_function
          (merge_unique with_caps local)
          body
    | Ast.Borrow (_, _, _, body, _) | Ast.SpawnScope (body, _) ->
        check_block checked_module checked_function with_caps body
    | Ast.Select (cases, _) ->
        List.iter
          (fun (case : Ast.select_case) ->
            Option.iter
              (check_expression checked_module checked_function with_caps)
              case.Ast.select_expr;
            check_block checked_module checked_function with_caps
              case.Ast.select_body)
          cases
    | Ast.Errdefer body ->
        check_block checked_module checked_function with_caps body
  in
  List.iter
    (fun checked_module ->
      let module_name = checked_module.Checker.checked_module_name in
      let _module_info = module_info module_name in
      List.iter
        (fun checked_function ->
          let name =
            checked_function.Checker.checked_function_info
              .func_qualified_name
          in
          let inferred_requirements = required name in
          let module_caps = checked_module.checked_module_caps in
          let module_effects = checked_module.checked_module_effects in
          (match checked_function.checked_function_info.func_caps with
          | Some explicit_caps ->
              if
                checked_module.checked_module_caps <> None
                && not
                     (subset explicit_caps
                        (Option.value ~default:[] module_caps))
              then
                Check_error.fail ~code:"E_CAP_OUTSIDE_MODULE"
                  ~message:
                    ("explicit function caps exceed module envelope: "
                   ^ checked_function.checked_function_info.func_short_name)
                  ()
          | None -> ());
          if
            checked_module.checked_module_caps <> None
            && not
                 (subset inferred_requirements.caps
                    (Option.value ~default:[] module_caps))
          then
            Check_error.fail ~code:"E_CAP_OUTSIDE_MODULE"
              ~message:
                ("required caps exceed module envelope for `"
               ^ checked_function.checked_function_info.func_short_name ^ "`")
              ();
          (match checked_function.checked_function_info.func_effects with
          | Some [] -> ()
          | Some explicit_effects ->
              if not (subset inferred_requirements.effects explicit_effects)
              then
                Check_error.fail ~code:"E_EFFECT_NOT_SUBSET"
                  ~message:
                    ("function effects outside explicit #[effect]: required="
                    ^ String.concat ", " inferred_requirements.effects
                    ^ "; allowed="
                    ^ String.concat ", " explicit_effects)
                  ();
              if
                module_effects <> None
                && not
                     (subset explicit_effects
                        (Option.value ~default:[] module_effects))
              then
                Check_error.fail ~code:"E_EFFECT_OUTSIDE_MODULE"
                  ~message:"explicit function effects exceed module envelope" ()
          | None -> ());
          let explicit_pure =
            checked_function.checked_function_info.func_effects = Some []
          in
          if explicit_pure && inferred_requirements.effects <> [] then
            Check_error.fail ~code:"E_PURE_VIOLATION"
              ~message:
                ("pure function `"
               ^ checked_function.checked_function_info.func_short_name
               ^ "` has effects: "
                ^ String.concat ", " inferred_requirements.effects)
              ();
          if module_effects = Some [] && inferred_requirements.effects <> []
          then
            Check_error.fail ~code:"E_PURE_VIOLATION"
              ~message:
                ("module `#[effect(pure)]` forbids effects in `"
               ^ checked_function.checked_function_info.func_short_name ^ "`")
              ();
          if
            module_effects <> None
            && not
                 (subset inferred_requirements.effects
                    (Option.value ~default:[] module_effects))
          then
            Check_error.fail ~code:"E_EFFECT_OUTSIDE_MODULE"
              ~message:
                ("required effects exceed module envelope for `"
               ^ checked_function.checked_function_info.func_short_name ^ "`")
              ();
          check_block checked_module checked_function []
            checked_function.checked_function_body)
        checked_module.checked_functions)
    checked_modules;
  inferred
