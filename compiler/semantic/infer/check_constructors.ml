(* Constructor checking (records, enums, exceptions, named/mixed
   payloads, constructor values and module constructor/field targets)
   as a service functor over the inference context, following
   Check_patterns.Make / Check_operators.Make / Check_calls.Make /
   Check_closures.Make: the recursive expression checker is injected
   through the S module type and installed via a reference cell in
   the host module; arity counting is injected as a service delegating
   to the calls functor. *)

module type S = sig
  val check_expression :
    Check_context.t ->
    Check_context.vars ->
    Ast.expression ->
    Check_types.ty * Ast.expression

  val check_arity_count : string -> int -> int -> unit
end

module Make (S : S) = struct
  open Check_registry
  open Check_resolve
  open Check_types

  let rec check_constructor_value (ctx : Check_context.t) name =
    let checked_closure param_count call =
      let names =
        List.init param_count (fun index -> "__ctor_arg_" ^ string_of_int index)
      in
      let args =
        List.map
          (fun name -> { Ast.name = None; value = Ast.Variable name })
          names
      in
      let params = List.map (fun name -> (name, Ast.Unit, None)) names in
      Ast.Closure
        {
          closure_type_params = [];
          closure_type_param_constraints = [];
          closure_type_param_constraint_args = [];
          closure_params = params;
          closure_mutable_params = [];
          closure_return = None;
          closure_body = [ Ast.Expr (call args) ];
          closure_captures = [];
        }
    in
    match find_constructor ctx.module_name ctx.aliases ctx.registry name with
    | Some ctor -> (
        check_ctor_exposure ctx.registry ctx.module_name ctor;
        match ctor.ctor_kind with
        | RecordConstructor ->
            let type_info = Hashtbl.find ctx.registry.types ctor.ctor_type in
            let fields =
              match type_info.kind with RecordType fields -> fields | _ -> []
            in
            let type_args = fresh_type_args type_info.type_params in
            let substitution = replacements type_info.type_params type_args in
            let param_types =
              List.map
                (fun (field : field_info) ->
                  substitute_type substitution field.field_type)
                fields
            in
            let result_type = TNamed (ctor.ctor_type, type_args) in
            ( TFun (param_types, result_type),
              checked_closure (List.length fields) (fun args ->
                  Ast.Call (Ast.Constructor ctor.ctor_qualified_name, args)) )
        | EnumConstructor ->
            let type_info = Hashtbl.find ctx.registry.types ctor.ctor_type in
            let case =
              match type_info.kind with
              | EnumType cases ->
                  List.find
                    (fun (case : enum_case_info) ->
                      case.enum_case_name = ctor.ctor_short_name)
                    cases
              | _ ->
                  {
                    enum_case_name = ctor.ctor_short_name;
                    enum_payload = [];
                    enum_payload_names = [];
                  }
            in
            let type_args = fresh_type_args type_info.type_params in
            let substitution = replacements type_info.type_params type_args in
            let param_types =
              List.map (substitute_type substitution) case.enum_payload
            in
            let result_type = TNamed (ctor.ctor_type, type_args) in
            ( TFun (param_types, result_type),
              checked_closure (List.length case.enum_payload) (fun args ->
                  Ast.Call (Ast.Constructor ctor.ctor_qualified_name, args)) )
        | ExceptionConstructor ->
            let original_payload =
              match
                find_in ctx.registry.exception_payloads ctor.ctor_qualified_name
              with
              | Some payload -> payload
              | None -> []
            in
            let type_params =
              match
                find_in ctx.registry.exception_type_params
                  ctor.ctor_qualified_name
              with
              | Some params -> params
              | None -> []
            in
            let type_args = fresh_type_args type_params in
            let substitution = replacements type_params type_args in
            let param_types =
              List.map (substitute_type substitution) original_payload
            in
            ( TFun (param_types, TNamed ("exn", [])),
              checked_closure (List.length original_payload) (fun args ->
                  Ast.Call (Ast.Constructor ctor.ctor_qualified_name, args)) ))
    | None -> (
        match name with
        | "Some" ->
            let element = fresh_var () in
            ( TFun ([ element ], TOption element),
              checked_closure 1 (fun args ->
                  Ast.Call (Ast.Constructor "Some", args)) )
        | "None" ->
            let element = fresh_var () in
            ( TFun ([], TOption element),
              checked_closure 0 (fun args ->
                  Ast.Call (Ast.Constructor "None", args)) )
        | "Ok" ->
            let ok_type = fresh_var () in
            let error_type = fresh_var () in
            ( TFun ([ ok_type ], TResult (ok_type, error_type)),
              checked_closure 1 (fun args ->
                  Ast.Call (Ast.Constructor "Ok", args)) )
        | "Err" ->
            let ok_type = fresh_var () in
            let error_type = fresh_var () in
            ( TFun ([ error_type ], TResult (ok_type, error_type)),
              checked_closure 1 (fun args ->
                  Ast.Call (Ast.Constructor "Err", args)) )
        | _ ->
            fail ~code:"E_TYPE_UNKNOWN"
              ~message:("unknown constructor `" ^ name ^ "`")
              ())

  and check_constructor (ctx : Check_context.t) vars ctor arguments =
    check_ctor_exposure ctx.registry ctx.module_name ctor;
    match ctor.ctor_kind with
    | RecordConstructor -> check_record ctx vars ctor arguments
    | EnumConstructor -> check_enum_constructor ctx vars ctor arguments
    | ExceptionConstructor ->
        check_exception_constructor ctx vars ctor arguments

  and check_exception_constructor (ctx : Check_context.t) vars ctor arguments =
    let original_payload =
      match
        find_in ctx.registry.exception_payloads ctor.ctor_qualified_name
      with
      | Some payload -> payload
      | None -> []
    in
    let type_params =
      match
        find_in ctx.registry.exception_type_params ctor.ctor_qualified_name
      with
      | Some params -> params
      | None -> []
    in
    let type_args = fresh_type_args type_params in
    let substitution = replacements type_params type_args in
    let payload = List.map (substitute_type substitution) original_payload in
    let named =
      List.exists
        (fun (argument : Ast.argument) -> Option.is_some argument.name)
        arguments
    in
    let checked_args =
      if named then
        let payload_names =
          match
            find_in ctx.registry.exception_payload_names
              ctor.ctor_qualified_name
          with
          | Some names -> names
          | None -> []
        in
        let (case : enum_case_info) =
          {
            enum_case_name = ctor.ctor_short_name;
            enum_payload = original_payload;
            enum_payload_names = payload_names;
          }
        in
        check_named_payload ctx vars case substitution arguments
      else check_expected_args ctx vars payload arguments
    in
    ( TNamed ("exn", []),
      Ast.Call (Ast.Constructor ctor.ctor_qualified_name, checked_args) )

  and check_expected_args (ctx : Check_context.t) vars expected
      (arguments : Ast.argument list) =
    if
      List.exists
        (fun (argument : Ast.argument) -> Option.is_some argument.name)
        arguments
    then
      fail ~code:"E_TYPE_CONSTRUCTOR_FIELD_UNKNOWN"
        ~message:"named fields are supported for record constructors" ();
    S.check_arity_count "constructor" (List.length expected)
      (List.length arguments);
    List.map2
      (fun expected_type (argument : Ast.argument) ->
        let actual_type, checked_value =
          S.check_expression ctx vars argument.value
        in
        unify expected_type actual_type;
        ({ name = None; value = checked_value } : Ast.argument))
      expected arguments

  and check_enum_constructor (ctx : Check_context.t) vars ctor
      (arguments : Ast.argument list) =
    let type_info = Hashtbl.find ctx.registry.types ctor.ctor_type in
    let case =
      match type_info.kind with
      | EnumType cases ->
          List.find
            (fun (case : enum_case_info) ->
              case.enum_case_name = ctor.ctor_short_name)
            cases
      | _ ->
          fail ~code:"E_TYPE_ENUM" ~message:"constructor no longer matches enum"
            ()
    in
    let type_args = fresh_type_args type_info.type_params in
    let substitution = replacements type_info.type_params type_args in
    let named =
      List.exists
        (fun (argument : Ast.argument) -> Option.is_some argument.name)
        arguments
    in
    let checked_args =
      if named then check_named_payload ctx vars case substitution arguments
      else
        check_expected_args ctx vars
          (List.map (substitute_type substitution) case.enum_payload)
          arguments
    in
    Check_traits.check_named_type_constraints ctx.registry ctx.function_info
      (TNamed (ctor.ctor_type, type_args));
    ( TNamed (ctor.ctor_type, type_args),
      Ast.Call (Ast.Constructor ctor.ctor_qualified_name, checked_args) )

  and check_named_payload (ctx : Check_context.t) vars case substitution
      arguments =
    if case.enum_payload_names = [] then
      fail ~code:"E_TYPE_CONSTRUCTOR_FIELD_UNKNOWN"
        ~message:"enum constructor has no named payload" ();
    S.check_arity_count "constructor"
      (List.length case.enum_payload)
      (List.length arguments);
    let payload = List.map (substitute_type substitution) case.enum_payload in
    let rec take name scanned (remaining : Ast.argument list) =
      match remaining with
      | [] -> None
      | (argument : Ast.argument) :: rest ->
          if argument.name = Some name then Some (argument, scanned @ rest)
          else take name (scanned @ [ argument ]) rest
    in
    let rec scan names payload (checked : Ast.argument list) remaining =
      match (names, payload) with
      | [], [] ->
          if remaining = [] then List.rev checked
          else
            fail ~code:"E_TYPE_CONSTRUCTOR_FIELD_UNKNOWN"
              ~message:"unknown enum payload field" ()
      | name :: rest_names, expected_type :: rest_payload -> (
          match take name [] remaining with
          | None ->
              fail ~code:"E_TYPE_CONSTRUCTOR_FIELD"
                ~message:("missing payload field `" ^ name ^ "`")
                ()
          | Some (argument, rest) ->
              let actual_type, checked_value =
                S.check_expression ctx vars argument.value
              in
              unify expected_type actual_type;
              scan rest_names rest_payload
                (({ name = None; value = checked_value } : Ast.argument)
                :: checked)
                rest)
      | _ ->
          fail ~code:"E_TYPE_CONSTRUCTOR_ARITY"
            ~message:"malformed enum payload" ()
    in
    scan case.enum_payload_names payload [] arguments

  and check_record (ctx : Check_context.t) vars ctor
      (arguments : Ast.argument list) =
    let type_info = Hashtbl.find ctx.registry.types ctor.ctor_type in
    let fields =
      match type_info.kind with
      | RecordType fields -> fields
      | _ ->
          fail ~code:"E_TYPE_RECORD"
            ~message:"record constructor no longer matches record" ()
    in
    let type_args = fresh_type_args type_info.type_params in
    let substitution = replacements type_info.type_params type_args in
    let fields =
      List.map
        (fun (field : field_info) ->
          {
            field with
            field_type = substitute_type substitution field.field_type;
          })
        fields
    in
    let checked_args = check_mixed_record ctx vars fields arguments in
    Check_traits.check_named_type_constraints ctx.registry ctx.function_info
      (TNamed (ctor.ctor_type, type_args));
    ( TNamed (ctor.ctor_type, type_args),
      Ast.Call (Ast.Constructor ctor.ctor_qualified_name, checked_args) )

  and check_mixed_record (ctx : Check_context.t) vars (fields : field_info list)
      (arguments : Ast.argument list) =
    let rec take_named name scanned (remaining : Ast.argument list) =
      match remaining with
      | [] -> None
      | (argument : Ast.argument) :: rest ->
          if argument.name = Some name then Some (argument, scanned @ rest)
          else take_named name (scanned @ [ argument ]) rest
    in
    let rec reject_duplicates seen remaining =
      match remaining with
      | [] -> ()
      | (argument : Ast.argument) :: rest -> (
          match argument.name with
          | None -> reject_duplicates seen rest
          | Some name ->
              if List.mem name seen then
                fail ~code:"E_TYPE_CONSTRUCTOR_FIELD_DUPLICATE"
                  ~message:("duplicate field `" ^ name ^ "`")
                  ();
              reject_duplicates (name :: seen) rest)
    in
    let known_fields =
      List.map (fun (field : field_info) -> field.field_name) fields
    in
    List.iter
      (fun (argument : Ast.argument) ->
        match argument.name with
        | None -> ()
        | Some name ->
            if not (List.mem name known_fields) then
              fail ~code:"E_TYPE_CONSTRUCTOR_FIELD_UNKNOWN"
                ~message:("unknown field `" ^ name ^ "`")
                ())
      arguments;
    reject_duplicates [] arguments;
    let check_argument (field : field_info) (argument : Ast.argument) =
      let actual_type, checked_value =
        S.check_expression ctx vars argument.value
      in
      unify field.field_type actual_type;
      ({ name = None; value = checked_value } : Ast.argument)
    in
    let check_default (field : field_info) =
      match field.field_default with
      | Some default ->
          let actual_type, checked_value = S.check_expression ctx [] default in
          unify field.field_type actual_type;
          ({ name = None; value = checked_value } : Ast.argument)
      | None ->
          fail ~code:"E_TYPE_CONSTRUCTOR_FIELD"
            ~message:("missing field `" ^ field.field_name ^ "`")
            ()
    in
    let rec scan remaining_fields remaining_arguments checked named_mode =
      match remaining_fields with
      | [] ->
          if remaining_arguments = [] then List.rev checked
          else
            let rec duplicate_or_unknown = function
              | [] ->
                  fail ~code:"E_TYPE_CONSTRUCTOR_FIELD_UNKNOWN"
                    ~message:"unknown record field in constructor" ()
              | (argument : Ast.argument) :: rest -> (
                  match argument.name with
                  | None ->
                      fail ~code:"E_TYPE_CONSTRUCTOR_FIELD_UNKNOWN"
                        ~message:
                          "positional argument follows named argument or \
                           cannot fill remaining fields"
                        ()
                  | Some name ->
                      if List.mem name known_fields then
                        fail ~code:"E_TYPE_CONSTRUCTOR_FIELD_DUPLICATE"
                          ~message:("duplicate field `" ^ name ^ "`")
                          ()
                      else if rest = [] then
                        fail ~code:"E_TYPE_CONSTRUCTOR_FIELD_UNKNOWN"
                          ~message:("unknown field `" ^ name ^ "`")
                          ()
                      else duplicate_or_unknown rest)
            in
            duplicate_or_unknown remaining_arguments
      | (field : field_info) :: rest_fields -> (
          let named_argument =
            take_named field.field_name [] remaining_arguments
          in
          let positional_argument =
            match remaining_arguments with
            | (argument : Ast.argument) :: rest
              when argument.name = None && not named_mode ->
                Some (argument, rest)
            | _ -> None
          in
          let choice =
            if not named_mode then
              match positional_argument with
              | Some _ as argument -> argument
              | None -> named_argument
            else named_argument
          in
          match choice with
          | Some (argument, rest_arguments) ->
              let checked_argument = check_argument field argument in
              let named_now =
                match argument.name with None -> named_mode | Some _ -> true
              in
              scan rest_fields rest_arguments
                (checked_argument :: checked)
                named_now
          | None -> (
              match field.field_default with
              | Some _ ->
                  let checked_argument = check_default field in
                  scan rest_fields remaining_arguments
                    (checked_argument :: checked)
                    named_mode
              | None -> (
                  match remaining_arguments with
                  | (argument : Ast.argument) :: _ when argument.name <> None ->
                      fail ~code:"E_TYPE_CONSTRUCTOR_FIELD"
                        ~message:("missing field `" ^ field.field_name ^ "`")
                        ()
                  | _ ->
                      fail ~code:"E_TYPE_CONSTRUCTOR_FIELD"
                        ~message:("missing field `" ^ field.field_name ^ "`")
                        ())))
    in
    scan fields arguments [] false

  and module_constructor_target (ctx : Check_context.t) vars record field_name =
    let rec receiver_path expression accumulated =
      match expression with
      | Ast.Variable name -> Some (name :: accumulated)
      | Ast.Field (inner, field) -> receiver_path inner (field :: accumulated)
      | _ -> None
    in
    match receiver_path record [] with
    | Some (root :: _ as components) when not (List.mem_assoc root vars) -> (
        let component_name = String.concat "::" components in
        match find_module_key ctx.module_name ctx.registry component_name with
        | Some module_name ->
            let constructor_name = module_name ^ "::" ^ field_name in
            if find_in ctx.registry.constructors constructor_name <> None then
              Some constructor_name
            else None
        | None -> None)
    | _ -> None

  and module_field_target (ctx : Check_context.t) vars record field_name =
    let rec receiver_path expression accumulated =
      match expression with
      | Ast.Variable name -> Some (name :: accumulated)
      | Ast.Field (inner, field) -> receiver_path inner (field :: accumulated)
      | _ -> None
    in
    match receiver_path record [] with
    | Some (root :: _ as components) when not (List.mem_assoc root vars) -> (
        let component_name = String.concat "::" components in
        match find_module_key ctx.module_name ctx.registry component_name with
        | Some module_name ->
            let value_name = module_name ^ "::" ^ field_name in
            if find_in ctx.registry.values value_name <> None then
              Some value_name
            else None
        | None -> None)
    | _ -> None
end
