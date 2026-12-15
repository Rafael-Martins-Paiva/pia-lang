let collect_defined_names (module_ : Ast.module_) =
  let names = ref [] in
  List.iter
    (fun item ->
      match item with
      | Ast.Function func -> names := func.name :: !names
      | Ast.Record record -> names := record.name :: !names
      | Ast.Opaque opaque -> names := opaque.name :: !names
      | Ast.Enum enum ->
          names := enum.name :: !names;
          List.iter
            (fun (case : Ast.enum_case) -> names := case.name :: !names)
            enum.cases
      | Ast.Value value -> names := value.name :: !names
      | Ast.Trait trait -> names := trait.name :: !names
      | Ast.Exception exception_ -> names := exception_.name :: !names
      | Ast.TypeAlias type_alias -> names := type_alias.name :: !names
      | _ -> ())
    module_.items;
  List.rev !names

let rec render_type type_expr =
  match type_expr with
  | Ast.Unit -> "unit"
  | Ast.Bool -> "bool"
  | Ast.Int -> "int"
  | Ast.Float -> "float"
  | Ast.Str -> "str"
  | Ast.Bytes -> "bytes"
  | Ast.Named name -> name
  | Ast.TypeProjection (base, associated_type) -> base ^ "::" ^ associated_type
  | Ast.Apply (name, args) ->
      name ^ "[" ^ String.concat ", " (List.map render_type args) ^ "]"
  | Ast.ListOf item -> "list[" ^ render_type item ^ "]"
  | Ast.OptionOf item -> "option[" ^ render_type item ^ "]"
  | Ast.ResultOf (ok, error) ->
      "result[" ^ render_type ok ^ ", " ^ render_type error ^ "]"
  | Ast.TupleOf items ->
      "(" ^ String.concat ", " (List.map render_type items) ^ ")"
  | Ast.FunctionOf (params, return) ->
      "("
      ^ String.concat ", " (List.map render_type params)
      ^ ") -> " ^ render_type return

let rec checked_type_name type_ =
  match Check.prune type_ with
  | Check.TUnit -> "unit"
  | Check.TBool -> "bool"
  | Check.TInt -> "int"
  | Check.TFloat -> "float"
  | Check.TStr -> "str"
  | Check.TBytes -> "bytes"
  | Check.TList item -> "list[" ^ checked_type_name item ^ "]"
  | Check.TTuple items ->
      "(" ^ String.concat ", " (List.map checked_type_name items) ^ ")"
  | Check.TOption item -> "option[" ^ checked_type_name item ^ "]"
  | Check.TResult (ok, error) ->
      "result[" ^ checked_type_name ok ^ ", " ^ checked_type_name error ^ "]"
  | Check.TNamed (name, args) ->
      if args = [] then name
      else
        name ^ "[" ^ String.concat ", " (List.map checked_type_name args) ^ "]"
  | Check.TFun (params, return) ->
      "("
      ^ String.concat ", " (List.map checked_type_name params)
      ^ ") -> " ^ checked_type_name return
  | Check.TFunNamed (params, return) ->
      let rendered_params =
        List.map
          (fun (name, type_, default) ->
            name ^ ": " ^ checked_type_name type_
            ^ if default <> None then " =?" else "")
          params
      in
      "("
      ^ String.concat ", " rendered_params
      ^ ") -> " ^ checked_type_name return
  | Check.TVar var -> if var.name = "_" then "unknown" else var.name
  | Check.TError -> "error"

let rec checked_type_to_ast type_ =
  match Check.prune type_ with
  | Check.TUnit -> Ast.Unit
  | Check.TBool -> Ast.Bool
  | Check.TInt -> Ast.Int
  | Check.TFloat -> Ast.Float
  | Check.TStr -> Ast.Str
  | Check.TBytes -> Ast.Bytes
  | Check.TList item -> Ast.ListOf (checked_type_to_ast item)
  | Check.TTuple items -> Ast.TupleOf (List.map checked_type_to_ast items)
  | Check.TOption item -> Ast.OptionOf (checked_type_to_ast item)
  | Check.TResult (ok, error) ->
      Ast.ResultOf (checked_type_to_ast ok, checked_type_to_ast error)
  | Check.TNamed (name, args) ->
      if args = [] then Ast.Named name
      else Ast.Apply (name, List.map checked_type_to_ast args)
  | Check.TFun (params, return) ->
      Ast.FunctionOf
        (List.map checked_type_to_ast params, checked_type_to_ast return)
  | Check.TFunNamed (params, return) ->
      Ast.FunctionOf
        ( List.map (fun (_, type_, _) -> checked_type_to_ast type_) params,
          checked_type_to_ast return )
  | Check.TVar var -> Ast.Named var.name
  | Check.TError -> Ast.Unit
