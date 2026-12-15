open Check_types

type field_info = {
  field_name : string;
  field_type : ty;
  field_default : Ast.expression option;
}

type enum_case_info = {
  enum_case_name : string;
  enum_payload : ty list;
  enum_payload_names : string list;
}

type type_kind =
  | RecordType of field_info list
  | EnumType of enum_case_info list

type type_info = {
  type_qualified_name : string;
  type_module : string;
  type_short_name : string;
  type_attributes : Ast.attribute list;
  type_params : string list;
  type_param_constraints : (string * string list) list;
  type_param_constraint_args : (string * string * ty list) list;
  kind : type_kind;
}

type constructor_kind =
  | EnumConstructor
  | RecordConstructor
  | ExceptionConstructor

type constructor_info = {
  ctor_qualified_name : string;
  ctor_short_name : string;
  ctor_module : string;
  ctor_kind : constructor_kind;
  ctor_type : string;
}

module type S = sig
  type registry
  type aliases

  val find_constructor :
    string -> aliases -> registry -> string -> constructor_info option

  val check_ctor_exposure : registry -> string -> constructor_info -> unit
  val constructor_type_args : registry -> constructor_info -> ty -> ty list
  val find_type : registry -> string -> type_info
  val find_type_opt : registry -> string -> type_info option
  val find_exception_payload : registry -> string -> ty list option
  val find_exception_payload_names : registry -> string -> string list option
  val find_exception_type_params : registry -> string -> string list option
end

module Make (R : S) = struct
  let fail = Check_error.fail
  let fresh_var = Check_types.fresh_var
  let prune = Check_types.prune
  let unify = Check_types.unify
  let type_name = Check_types.type_name
  let replacements = Check_types.replacements
  let substitute_type = Check_types.substitute_type
  let fresh_type_args = Check_types.fresh_type_args
  let constructor_short = Check_pattern_util.constructor_short

  let rec check_pattern current_module aliases registry scrutinee_type pattern =
    let expanded = Check_pattern_util.expand_or_pattern pattern in
    let pattern =
      match expanded with
      | [ single ] -> single
      | alternatives -> Check_pattern_util.list_to_or alternatives
    in
    check_pattern_one current_module aliases registry scrutinee_type pattern

  and check_pattern_one current_module aliases registry scrutinee_type pattern =
    match pattern with
    | Ast.AnyPattern -> ([], Ast.AnyPattern)
    | Ast.VariablePattern name ->
        ([ (name, (scrutinee_type, false, None)) ], Ast.VariablePattern name)
    | Ast.LiteralPattern literal ->
        let literal_type, _ = Check_types.literal_type literal in
        unify scrutinee_type literal_type;
        ([], Ast.LiteralPattern literal)
    | Ast.ConstructorPattern (name, nested_patterns) ->
        check_constructor_pattern current_module aliases registry scrutinee_type
          name nested_patterns
    | Ast.ConstructorNamedPattern (name, named_patterns) ->
        check_constructor_named_pattern current_module aliases registry
          scrutinee_type name named_patterns
    | Ast.ListPattern patterns ->
        let element_type =
          match prune scrutinee_type with
          | TList element -> element
          | TVar _ -> fresh_var ()
          | _ -> scrutinee_type
        in
        unify scrutinee_type (TList element_type);
        let rec check_items remaining =
          match remaining with
          | [] -> ([], [])
          | Ast.RestPattern name :: rest ->
              if rest <> [] then
                fail ~code:"E_MATCH_PATTERN"
                  ~message:"rest pattern must be last" ();
              ( [ (name, (TList element_type, false, None)) ],
                [ Ast.RestPattern name ] )
          | pattern :: rest ->
              let pattern_vars, checked_pattern =
                check_pattern current_module aliases registry element_type
                  pattern
              in
              let rest_vars, checked_rest = check_items rest in
              (pattern_vars @ rest_vars, checked_pattern :: checked_rest)
        in
        let pattern_vars, checked = check_items patterns in
        (pattern_vars, Ast.ListPattern checked)
    | Ast.RestPattern _ ->
        fail ~code:"E_MATCH_PATTERN"
          ~message:"rest pattern is only valid inside list patterns" ()
    | Ast.TuplePattern patterns -> (
        match prune scrutinee_type with
        | TTuple items when List.length items = List.length patterns ->
            let checked =
              List.map2
                (check_pattern current_module aliases registry)
                items patterns
            in
            ( List.concat_map fst checked,
              Ast.TuplePattern (List.map snd checked) )
        | TVar _ ->
            let items = List.map (fun _ -> fresh_var ()) patterns in
            unify scrutinee_type (TTuple items);
            let checked =
              List.map2
                (check_pattern current_module aliases registry)
                items patterns
            in
            ( List.concat_map fst checked,
              Ast.TuplePattern (List.map snd checked) )
        | _ ->
            fail ~code:"E_MATCH_PATTERN_TYPE"
              ~message:"tuple pattern does not match scrutinee" ())
    | Ast.OrPattern (left, right) ->
        let left_vars, checked_left =
          check_pattern current_module aliases registry scrutinee_type left
        in
        let right_vars, checked_right =
          check_pattern current_module aliases registry scrutinee_type right
        in
        let bound_names vars =
          List.sort_uniq String.compare (List.map fst vars)
        in
        let left_names = bound_names left_vars in
        let right_names = bound_names right_vars in
        if left_names <> right_names then
          fail ~code:"E_MATCH_PATTERN_VARS"
            ~message:
              ("or-patterns require both alternatives to bind the same \
                variables; left="
              ^ String.concat "," left_names
              ^ "; right="
              ^ String.concat "," right_names)
            ();
        List.iter
          (fun name ->
            let left_type =
              match List.assoc_opt name left_vars with
              | Some (type_, _, _) -> type_
              | None -> TError
            in
            let right_type =
              match List.assoc_opt name right_vars with
              | Some (type_, _, _) -> type_
              | None -> TError
            in
            unify left_type right_type)
          left_names;
        (left_vars, Ast.OrPattern (checked_left, checked_right))

  and check_named_patterns current_module aliases registry name payload_names
      payload_types named_patterns =
    let payload_count = List.length payload_types in
    if payload_names = [] || List.length payload_names <> payload_count then
      fail ~code:"E_MATCH_PATTERN_FIELD"
        ~message:("constructor `" ^ name ^ "` has no named payload")
        ();
    let rec reject_duplicates seen remaining =
      match remaining with
      | [] -> ()
      | (field_name, _) :: rest ->
          if List.mem field_name seen then
            fail ~code:"E_MATCH_PATTERN_FIELD_DUPLICATE"
              ~message:("duplicate payload field `" ^ field_name ^ "`")
              ();
          reject_duplicates (field_name :: seen) rest
    in
    reject_duplicates [] named_patterns;
    List.iter
      (fun (field_name, _) ->
        if not (List.mem field_name payload_names) then
          fail ~code:"E_MATCH_PATTERN_FIELD"
            ~message:("unknown payload field `" ^ field_name ^ "`")
            ())
      named_patterns;
    let find_named field_name =
      match
        List.find_opt (fun (name_, _) -> name_ = field_name) named_patterns
      with
      | Some (_, pattern) -> pattern
      | None ->
          fail ~code:"E_MATCH_PATTERN_FIELD"
            ~message:("missing payload field `" ^ field_name ^ "`")
            ()
    in
    List.iter
      (fun field_name ->
        if not (List.mem_assoc field_name named_patterns) then
          fail ~code:"E_MATCH_PATTERN_FIELD"
            ~message:("missing payload field `" ^ field_name ^ "`")
            ())
      payload_names;
    let rec collect fields types accumulated_vars accumulated_patterns =
      match (fields, types) with
      | [], [] -> (accumulated_vars, accumulated_patterns)
      | field_name :: rest_fields, expected_type :: rest_types ->
          let raw_pattern = find_named field_name in
          let pattern_vars, checked_pattern =
            check_pattern current_module aliases registry expected_type
              raw_pattern
          in
          collect rest_fields rest_types
            (accumulated_vars @ pattern_vars)
            (accumulated_patterns @ [ checked_pattern ])
      | _ ->
          fail ~code:"E_MATCH_PATTERN_ARITY" ~message:"malformed named payload"
            ()
    in
    collect payload_names payload_types [] []

  and check_constructor_named_pattern current_module aliases registry
      scrutinee_type name named_patterns =
    let constructor =
      match R.find_constructor current_module aliases registry name with
      | Some constructor -> constructor
      | None ->
          fail ~code:"E_MATCH_PATTERN_CONSTRUCTOR"
            ~message:("unknown constructor `" ^ name ^ "` in pattern")
            ()
    in
    R.check_ctor_exposure registry current_module constructor;
    match constructor.ctor_kind with
    | EnumConstructor -> (
        let type_info = R.find_type registry constructor.ctor_type in
        match type_info.kind with
        | RecordType _ ->
            fail ~code:"E_MATCH_PATTERN_CONSTRUCTOR"
              ~message:"record constructor used as enum constructor" ()
        | EnumType cases ->
            let case =
              List.find
                (fun case -> case.enum_case_name = constructor.ctor_short_name)
                cases
            in
            let type_args =
              R.constructor_type_args registry constructor scrutinee_type
            in
            let substitution = replacements type_info.type_params type_args in
            let payload_types =
              List.map (substitute_type substitution) case.enum_payload
            in
            let pattern_vars, ordered_patterns =
              check_named_patterns current_module aliases registry name
                case.enum_payload_names payload_types named_patterns
            in
            ( pattern_vars,
              Ast.ConstructorPattern
                (constructor.ctor_qualified_name, ordered_patterns) ))
    | RecordConstructor -> (
        let type_info = R.find_type registry constructor.ctor_type in
        match type_info.kind with
        | RecordType fields ->
            let type_args =
              R.constructor_type_args registry constructor scrutinee_type
            in
            let substitution = replacements type_info.type_params type_args in
            let payload_names =
              List.map (fun field -> field.field_name) fields
            in
            let payload_types =
              List.map
                (fun field -> substitute_type substitution field.field_type)
                fields
            in
            let pattern_vars, ordered_patterns =
              check_named_patterns current_module aliases registry name
                payload_names payload_types named_patterns
            in
            ( pattern_vars,
              Ast.ConstructorPattern
                (constructor.ctor_qualified_name, ordered_patterns) )
        | EnumType _ ->
            fail ~code:"E_MATCH_PATTERN_CONSTRUCTOR"
              ~message:"record constructor no longer matches record" ())
    | ExceptionConstructor ->
        let payload =
          match
            R.find_exception_payload registry constructor.ctor_qualified_name
          with
          | Some payload -> payload
          | None -> []
        in
        let payload_names =
          match
            R.find_exception_payload_names registry
              constructor.ctor_qualified_name
          with
          | Some names -> names
          | None -> []
        in
        let type_params =
          match
            R.find_exception_type_params registry
              constructor.ctor_qualified_name
          with
          | Some params -> params
          | None -> []
        in
        let type_args = fresh_type_args type_params in
        let substitution = replacements type_params type_args in
        let payload = List.map (substitute_type substitution) payload in
        let pattern_vars, ordered_patterns =
          check_named_patterns current_module aliases registry name
            payload_names payload named_patterns
        in
        unify scrutinee_type (TNamed ("exn", []));
        ( pattern_vars,
          Ast.ConstructorPattern
            (constructor.ctor_qualified_name, ordered_patterns) )

  and check_constructor_pattern current_module aliases registry scrutinee_type
      name nested_patterns =
    if name = "Some" then (
      let element_type =
        match prune scrutinee_type with
        | TOption element -> element
        | TVar _ -> fresh_var ()
        | _ -> scrutinee_type
      in
      unify scrutinee_type (TOption element_type);
      Check_pattern_util.check_pattern_arity name 1
        (List.length nested_patterns);
      let vars, checked =
        check_pattern current_module aliases registry element_type
          (List.hd nested_patterns)
      in
      (vars, Ast.ConstructorPattern ("Some", [ checked ])))
    else if name = "None" then (
      let element_type =
        match prune scrutinee_type with
        | TOption element -> element
        | TVar _ -> fresh_var ()
        | _ -> scrutinee_type
      in
      unify scrutinee_type (TOption element_type);
      Check_pattern_util.check_pattern_arity name 0
        (List.length nested_patterns);
      ([], Ast.ConstructorPattern ("None", [])))
    else if name = "Ok" then (
      let ok_type =
        match prune scrutinee_type with
        | TResult (ok, _) -> ok
        | TVar _ -> fresh_var ()
        | _ -> scrutinee_type
      in
      let error_type =
        match prune scrutinee_type with
        | TResult (_, error) -> error
        | TVar _ -> fresh_var ()
        | _ -> scrutinee_type
      in
      unify scrutinee_type (TResult (ok_type, error_type));
      Check_pattern_util.check_pattern_arity name 1
        (List.length nested_patterns);
      let vars, checked =
        check_pattern current_module aliases registry ok_type
          (List.hd nested_patterns)
      in
      (vars, Ast.ConstructorPattern ("Ok", [ checked ])))
    else if name = "Err" then (
      let ok_type =
        match prune scrutinee_type with
        | TResult (ok, _) -> ok
        | TVar _ -> fresh_var ()
        | _ -> scrutinee_type
      in
      let error_type =
        match prune scrutinee_type with
        | TResult (_, error) -> error
        | TVar _ -> fresh_var ()
        | _ -> scrutinee_type
      in
      unify scrutinee_type (TResult (ok_type, error_type));
      Check_pattern_util.check_pattern_arity name 1
        (List.length nested_patterns);
      let vars, checked =
        check_pattern current_module aliases registry error_type
          (List.hd nested_patterns)
      in
      (vars, Ast.ConstructorPattern ("Err", [ checked ])))
    else
      match R.find_constructor current_module aliases registry name with
      | None ->
          fail ~code:"E_MATCH_PATTERN_CONSTRUCTOR"
            ~message:("unknown constructor `" ^ name ^ "` in pattern")
            ()
      | Some ctor -> (
          R.check_ctor_exposure registry current_module ctor;
          match ctor.ctor_kind with
          | ExceptionConstructor ->
              let payload =
                match
                  R.find_exception_payload registry ctor.ctor_qualified_name
                with
                | Some payload -> payload
                | None -> []
              in
              let type_params =
                match
                  R.find_exception_type_params registry ctor.ctor_qualified_name
                with
                | Some params -> params
                | None -> []
              in
              let type_args = fresh_type_args type_params in
              let substitution = replacements type_params type_args in
              let payload = List.map (substitute_type substitution) payload in
              unify scrutinee_type (TNamed ("exn", []));
              Check_pattern_util.check_pattern_arity name (List.length payload)
                (List.length nested_patterns);
              let checked =
                List.map2
                  (check_pattern current_module aliases registry)
                  payload nested_patterns
              in
              ( List.concat_map fst checked,
                Ast.ConstructorPattern
                  (ctor.ctor_qualified_name, List.map snd checked) )
          | RecordConstructor -> (
              let type_info = R.find_type registry ctor.ctor_type in
              let type_args =
                R.constructor_type_args registry ctor scrutinee_type
              in
              let substitution = replacements type_info.type_params type_args in
              match type_info.kind with
              | RecordType fields -> (
                  match nested_patterns with
                  | [] ->
                      ([], Ast.ConstructorPattern (ctor.ctor_qualified_name, []))
                  | _ ->
                      Check_pattern_util.check_pattern_arity name
                        (List.length fields)
                        (List.length nested_patterns);
                      let payload_types =
                        List.map
                          (fun field ->
                            substitute_type substitution field.field_type)
                          fields
                      in
                      let checked =
                        List.map2
                          (check_pattern current_module aliases registry)
                          payload_types nested_patterns
                      in
                      ( List.concat_map fst checked,
                        Ast.ConstructorPattern
                          (ctor.ctor_qualified_name, List.map snd checked) ))
              | EnumType _ ->
                  fail ~code:"E_MATCH_PATTERN_CONSTRUCTOR"
                    ~message:"record constructor no longer matches record" ())
          | EnumConstructor -> (
              let type_info = R.find_type registry ctor.ctor_type in
              match type_info.kind with
              | RecordType _ ->
                  fail ~code:"E_MATCH_PATTERN_CONSTRUCTOR"
                    ~message:"record constructor used as enum constructor" ()
              | EnumType cases ->
                  let case =
                    List.find
                      (fun case -> case.enum_case_name = ctor.ctor_short_name)
                      cases
                  in
                  let type_args =
                    R.constructor_type_args registry ctor scrutinee_type
                  in
                  let substitution =
                    replacements type_info.type_params type_args
                  in
                  Check_pattern_util.check_pattern_arity name
                    (List.length case.enum_payload)
                    (List.length nested_patterns);
                  let payload_types =
                    List.map (substitute_type substitution) case.enum_payload
                  in
                  let checked =
                    List.map2
                      (check_pattern current_module aliases registry)
                      payload_types nested_patterns
                  in
                  ( List.concat_map fst checked,
                    Ast.ConstructorPattern
                      (ctor.ctor_qualified_name, List.map snd checked) )))

  (* Pattern-matrix usefulness (Maranget): a query vector is useful
     with respect to a matrix when some value matches the query but no
     matrix row. Exhaustiveness is "wildcard not useful"; a case is
     redundant when none of its root patterns is useful against the
     earlier unguarded matrix. This gives union coverage (a value
     covered only by several earlier cases together) and scalar
     coverage (int/str/float literals without a wildcard are not
     exhaustive), beyond single-pattern subsumption. *)

  and expand_row row =
    match row with
    | [] -> [ [] ]
    | pattern :: rest ->
        List.concat_map
          (fun alternative ->
            List.map (fun rest_row -> alternative :: rest_row) (expand_row rest))
          (Check_pattern_util.expand_or_pattern pattern)

  and expand_rows rows = List.concat_map expand_row rows

  and signature_of_type registry type_ =
    match prune type_ with
    | TUnit -> [ ("unit", []) ]
    | TBool -> [ ("true", []); ("false", []) ]
    | TOption element -> [ ("Some", [ element ]); ("None", []) ]
    | TResult (ok, error) -> [ ("Ok", [ ok ]); ("Err", [ error ]) ]
    | TList element -> [ ("[]", []); ("Cons", [ element; TList element ]) ]
    | TTuple items -> [ ("tuple", items) ]
    | TNamed (type_name, type_args) -> (
        match R.find_type_opt registry type_name with
        | None -> []
        | Some type_info ->
            let substitution =
              replacements type_info.type_params type_args
            in
            (match type_info.kind with
             | RecordType fields ->
                 [
                   ( type_info.type_short_name,
                     List.map
                       (fun field ->
                         substitute_type substitution field.field_type)
                       fields );
                 ]
             | EnumType cases ->
                 List.map
                   (fun case ->
                     ( case.enum_case_name,
                       List.map
                         (substitute_type substitution)
                         case.enum_payload ))
                   cases))
    | _ -> []

  and head_kind pattern =
    match pattern with
    | Ast.AnyPattern | Ast.VariablePattern _ | Ast.RestPattern _ ->
        `Wildcard
    | Ast.ConstructorPattern (name, args) ->
        `Constructor (constructor_short name, args)
    | Ast.ConstructorNamedPattern (name, fields) ->
        `Constructor (constructor_short name, List.map snd fields)
    | Ast.LiteralPattern literal -> `Literal literal
    | Ast.TuplePattern items -> `Tuple items
    | Ast.ListPattern items ->
        head_kind (Check_pattern_util.list_pattern_to_cons items)
    | Ast.OrPattern _ -> `Wildcard (* rows are or-expanded before use *)

  and literal_constructor = function
    | Ast.BoolLiteral true -> Some "true"
    | Ast.BoolLiteral false -> Some "false"
    | Ast.UnitLiteral -> Some "unit"
    | _ -> None

  and specialize_rows rows ctor_name payload_types =
    List.filter_map
      (fun row ->
        match row with
        | [] -> None
        | head :: rest -> (
            match head_kind head with
            | `Wildcard ->
                Some
                  (List.map (fun _ -> Ast.AnyPattern) payload_types @ rest)
            | `Constructor (name, args) when name = ctor_name ->
                Some (args @ rest)
            | `Literal literal
              when literal_constructor literal = Some ctor_name ->
                Some rest
            | `Tuple items when ctor_name = "tuple" -> Some (items @ rest)
            | _ -> None))
      rows

  and specialize_literal_rows rows literal =
    List.filter_map
      (fun row ->
        match row with
        | [] -> None
        | head :: rest -> (
            match head_kind head with
            | `Wildcard -> Some rest
            | `Literal actual when actual = literal -> Some rest
            | _ -> None))
      rows

  and default_rows rows =
    List.filter_map
      (fun row ->
        match row with
        | [] -> None
        | head :: rest -> (
            match head_kind head with `Wildcard -> Some rest | _ -> None))
      rows

  and useful registry rows types vector =
    match (types, vector) with
    | [], [] -> rows = []
    | _, [] | [], _ -> rows = []
    | type_ :: rest_types, pattern :: rest_vector -> (
        match pattern with
        | Ast.OrPattern (left, right) ->
            useful registry rows types (left :: rest_vector)
            || useful registry rows types (right :: rest_vector)
        | Ast.AnyPattern | Ast.VariablePattern _ | Ast.RestPattern _ ->
            let signature = signature_of_type registry type_ in
            let has_constructor name =
              List.exists
                (fun row ->
                  match row with
                  | [] -> false
                  | head :: _ -> (
                      match head_kind head with
                      | `Constructor (actual, _) -> actual = name
                      | `Literal literal ->
                          literal_constructor literal = Some name
                      | `Tuple _ -> name = "tuple"
                      | `Wildcard -> false))
                rows
            in
            let complete =
              signature <> []
              && List.for_all (fun (name, _) -> has_constructor name) signature
            in
            if complete then
              List.exists
                (fun (name, payload_types) ->
                  useful registry
                    (specialize_rows rows name payload_types)
                    (payload_types @ rest_types)
                    (List.map (fun _ -> Ast.AnyPattern) payload_types
                    @ rest_vector))
                signature
            else useful registry (default_rows rows) rest_types rest_vector
        | Ast.ConstructorPattern (name, args) ->
            let short_name = constructor_short name in
            let payload_types =
              match List.assoc_opt short_name (signature_of_type registry type_) with
              | Some payload_types -> payload_types
              | None -> List.map (fun _ -> fresh_var ()) args
            in
            useful registry
              (specialize_rows rows short_name payload_types)
              (payload_types @ rest_types) (args @ rest_vector)
        | Ast.ConstructorNamedPattern (name, fields) ->
            useful registry rows types
              (Ast.ConstructorPattern (name, List.map snd fields)
              :: rest_vector)
        | Ast.TuplePattern items ->
            let payload_types =
              match prune type_ with
              | TTuple items -> items
              | _ -> List.map (fun _ -> fresh_var ()) items
            in
            useful registry
              (specialize_rows rows "tuple" payload_types)
              (payload_types @ rest_types) (items @ rest_vector)
        | Ast.ListPattern items ->
            useful registry rows types
              (Check_pattern_util.list_pattern_to_cons items :: rest_vector)
        | Ast.LiteralPattern literal ->
            useful registry (specialize_literal_rows rows literal) rest_types
              rest_vector)

  and vector_exhaustive registry types rows =
    match types with
    | [] -> true
    | first :: _ when prune first = TError -> true
    | _ ->
        not
          (useful registry (expand_rows rows) types
             (List.map (fun _ -> Ast.AnyPattern) types))

  and check_exhaustiveness_basic registry scrutinee_type (cases : Ast.case list)
      =
    let has_unconditional_any =
      List.exists
        (fun (case : Ast.case) ->
          case.guard = None
          && List.exists
               (fun pattern ->
                 match pattern with
                 | Ast.AnyPattern | Ast.VariablePattern _ -> true
                 | Ast.ListPattern [ Ast.RestPattern _ ] -> true
                 | _ -> false)
               (Check_pattern_util.pattern_roots case.pattern))
        cases
    in
    if has_unconditional_any then ()
    else
      match scrutinee_type with
      | TUnit ->
          require_patterns "unit" (matching_literal Ast.UnitLiteral) cases
      | TBool ->
          let has bool_value =
            List.exists
              (fun (case : Ast.case) ->
                case.guard = None
                && List.exists
                     (fun pattern ->
                       pattern = Ast.LiteralPattern (Ast.BoolLiteral bool_value))
                     (Check_pattern_util.pattern_roots case.pattern))
              cases
          in
          if not (has true && has false) then non_exhaustive "bool"
      | TOption _ ->
          let has_constructor name =
            List.exists
              (fun (case : Ast.case) ->
                case.guard = None
                && List.exists
                     (fun pattern ->
                       match pattern with
                       | Ast.ConstructorPattern (name_, _) ->
                           constructor_short name_ = name
                       | _ -> false)
                     (Check_pattern_util.pattern_roots case.pattern))
              cases
          in
          if not (has_constructor "Some" && has_constructor "None") then
            non_exhaustive "option"
      | TResult _ ->
          let has_constructor name =
            List.exists
              (fun (case : Ast.case) ->
                case.guard = None
                && List.exists
                     (fun pattern ->
                       match pattern with
                       | Ast.ConstructorPattern (name_, _) ->
                           constructor_short name_ = name
                       | _ -> false)
                     (Check_pattern_util.pattern_roots case.pattern))
              cases
          in
          if not (has_constructor "Ok" && has_constructor "Err") then
            non_exhaustive "result"
      | TNamed (type_name, _) -> (
          match R.find_type_opt registry type_name with
          | None -> ()
          | Some type_info -> (
              match type_info.kind with
              | RecordType _ ->
                  let constructor_name = type_info.type_short_name in
                  let has_constructor =
                    List.exists
                      (fun (case : Ast.case) ->
                        case.guard = None
                        && List.exists
                             (fun pattern ->
                               match pattern with
                               | Ast.ConstructorPattern (name, _) ->
                                   constructor_short name = constructor_name
                               | _ -> false)
                             (Check_pattern_util.pattern_roots case.pattern))
                      cases
                  in
                  if not has_constructor then
                    non_exhaustive type_info.type_short_name
              | EnumType enum_cases ->
                  let required =
                    List.map (fun case -> case.enum_case_name) enum_cases
                  in
                  let present =
                    List.concat_map
                      (fun (case : Ast.case) ->
                        if case.guard <> None then []
                        else
                          List.filter_map
                            (fun pattern ->
                              match pattern with
                              | Ast.ConstructorPattern (name, _) ->
                                  Some (constructor_short name)
                              | _ -> None)
                            (Check_pattern_util.pattern_roots case.pattern))
                      cases
                  in
                  let missing =
                    List.filter
                      (fun name -> not (List.mem name present))
                      required
                  in
                  if missing <> [] then
                    non_exhaustive (String.concat ", " missing)))
      | _ -> ()

  and warn_redundant_cases registry scrutinee_type cases =
    let rec scan earlier_rows = function
      | [] -> ()
      | (case : Ast.case) :: rest ->
          let redundant =
            List.for_all
              (fun root ->
                not
                  (useful registry earlier_rows [ scrutinee_type ]
                     [ root ]))
              (Check_pattern_util.pattern_roots case.pattern)
          in
          if redundant && earlier_rows <> [] then
            Check_session.warnings :=
              Diagnostic.warning ~code:"E_MATCH_REDUNDANT_CASE"
                ~message:
                  "unreachable match case: an earlier case already matches these values"
                ?span:case.span
                ~hints:[ "remove this case or narrow the earlier pattern" ]
                ()
              :: !Check_session.warnings;
          let earlier_rows =
            if case.guard = None then
              earlier_rows
              @ List.map
                  (fun root -> [ root ])
                  (Check_pattern_util.expand_or_pattern case.pattern)
            else earlier_rows
          in
          scan earlier_rows rest
    in
    scan [] cases

  and check_exhaustiveness registry scrutinee_type (cases : Ast.case list) =
    warn_redundant_cases registry scrutinee_type cases;
    let patterns =
      List.concat_map
        (fun (case : Ast.case) ->
          if case.guard = None then
            Check_pattern_util.pattern_roots case.pattern
          else [])
        cases
    in
    let rows = List.map (fun pattern -> [ pattern ]) patterns in
    if not (vector_exhaustive registry [ scrutinee_type ] rows) then
      non_exhaustive (type_name scrutinee_type)

  and matching_literal literal cases =
    List.exists
      (fun (case : Ast.case) ->
        case.guard = None
        && List.exists
             (fun pattern -> pattern = Ast.LiteralPattern literal)
             (Check_pattern_util.pattern_roots case.pattern))
      cases

  and require_patterns what present cases =
    if not (present cases) then non_exhaustive what

  and non_exhaustive what =
    fail ~code:"E_MATCH_NON_EXHAUSTIVE"
      ~message:("non-exhaustive match on " ^ what)
      ~hints:[ "add missing constructors or `case _:`" ]
      ()
end
