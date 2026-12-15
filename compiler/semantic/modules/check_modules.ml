type expanded_module = string * string * string * Ast.module_

let rec expand_nested_modules (modules : expanded_module list) =
  List.concat_map
    (fun (module_name, module_path, module_source, (module_ : Ast.module_)) ->
      let own_items =
        List.filter
          (fun item -> match item with Ast.Submodule _ -> false | _ -> true)
          module_.items
      in
      let own_module =
        ( module_name,
          module_path,
          module_source,
          { module_ with Ast.items = own_items } )
      in
      let nested =
        List.filter_map
          (fun item ->
            match item with
            | Ast.Submodule nested -> (
                match nested.name with
                | None ->
                    Check_error.fail ~code:"E_PARSE_UNEXPECTED_TOKEN"
                      ~message:"nested module requires a name" ?span:nested.span
                      ()
                | Some name ->
                    let nested_name =
                      module_name ^ "::" ^ Check.module_key name
                    in
                    let nested_module = { nested with Ast.name = Some name } in
                    Some (nested_name, module_path, module_source, nested_module)
                )
            | _ -> None)
          module_.items
      in
      let recursive_nested = expand_nested_modules nested in
      own_module :: recursive_nested)
    modules
