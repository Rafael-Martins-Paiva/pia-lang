open Cgen_emitter
open Cgen_mono

let c_params count =
  if count = 0 then "void"
  else
    String.concat ", "
      (List.init count (fun index -> Printf.sprintf "PValue a%d" index))

let c_args count =
  String.concat ", " (List.init count (fun index -> Printf.sprintf "a%d" index))

let constructor_arity registry constructor =
  match constructor.Check_patterns.ctor_kind with
  | Check_patterns.RecordConstructor -> (
      match find_in registry.Check_registry.types constructor.ctor_type with
      | Some { kind = Check_patterns.RecordType fields; _ } ->
          List.length fields
      | _ -> 0)
  | Check_patterns.EnumConstructor -> (
      match find_in registry.Check_registry.types constructor.ctor_type with
      | Some { kind = Check_patterns.EnumType cases; _ } -> (
          match
            List.find_opt
              (fun case ->
                case.Check_patterns.enum_case_name = constructor.ctor_short_name)
              cases
          with
          | Some case -> List.length case.enum_payload
          | None -> 0)
      | _ -> 0)
  | Check_patterns.ExceptionConstructor -> (
      match
        find_in registry.Check_registry.exception_payloads
          constructor.ctor_qualified_name
      with
      | Some payload -> List.length payload
      | None -> 0)

let emit_constructor_definitions emitter registry ~skip_prefixes =
  let is_skipped qualified_name =
    List.exists
      (fun prefix -> String.starts_with ~prefix qualified_name)
      skip_prefixes
  in
  let constructors =
    Hashtbl.fold
      (fun _ constructor accumulated -> constructor :: accumulated)
      registry.Check_registry.constructors []
    |> List.sort (fun left right ->
           compare left.Check_patterns.ctor_qualified_name
             right.Check_patterns.ctor_qualified_name)
  in
  List.iter
    (fun constructor ->
      let name =
        constructor_name constructor.Check_patterns.ctor_qualified_name
      in
      let count = constructor_arity registry constructor in
      if is_skipped constructor.Check_patterns.ctor_qualified_name then
        (* Contract-only module: the definition lives in the linked
           object; declare it so importer code can call it. *)
        emitf emitter "PValue %s(%s);" name (c_params count)
      else
        let short_name = constructor.ctor_short_name in
        emitf emitter "PValue %s(%s);" name (c_params count);
        match constructor.ctor_kind with
        | Check_patterns.RecordConstructor ->
            let field_names =
              match
                find_in registry.Check_registry.types constructor.ctor_type
              with
              | Some { kind = Check_patterns.RecordType fields; _ } ->
                  List.map (fun field -> field.Check_patterns.field_name) fields
              | _ -> []
            in
            let type_short_name = constructor.ctor_short_name in
            emitf emitter "PIA_WEAK PValue %s(%s) {" name (c_params count);
            (if count = 0 then
               emitf emitter "return pia_record_new(%s, 0, NULL, NULL);"
                 (c_string type_short_name)
             else
               let rendered_field_names =
                 String.concat ", " (List.map c_string field_names)
               in
               let rendered_args =
                 String.concat ", "
                   (List.init count (fun index -> Printf.sprintf "a%d" index))
               in
               emitf emitter "PValue items[%d] = { %s };" count rendered_args;
               emitf emitter "const char *field_names[%d] = { %s };" count
                 rendered_field_names;
               emitf emitter
                 "return pia_record_new(%s, %d, field_names, items);"
                 (c_string type_short_name) count);
            emit emitter "}"
        | Check_patterns.EnumConstructor ->
            emitf emitter "PIA_WEAK PValue %s(%s) {" name (c_params count);
            if count = 0 then
              emitf emitter "return pia_enum_new(%s, 0, NULL);"
                (c_string short_name)
            else (
              emitf emitter "PValue items[%d] = { %s };" count (c_args count);
              emitf emitter "return pia_enum_new(%s, %d, items);"
                (c_string short_name) count);
            emit emitter "}"
        | Check_patterns.ExceptionConstructor ->
            emitf emitter "PIA_WEAK PValue %s(%s) {" name (c_params count);
            if count = 0 then
              emitf emitter "return pia_exception_new(%s, 0, NULL);"
                (c_string short_name)
            else (
              emitf emitter "PValue items[%d] = { %s };" count (c_args count);
              emitf emitter "return pia_exception_new(%s, %d, items);"
                (c_string short_name) count);
            emit emitter "}")
    constructors

let emit_function_prototypes emitter registry =
  let functions =
    Hashtbl.fold
      (fun _ func accumulated -> func :: accumulated)
      registry.Check_registry.functions []
    |> List.sort (fun left right ->
           compare left.Check_registry.func_qualified_name
             right.Check_registry.func_qualified_name)
  in
  List.iter
    (fun func ->
      let dictionary_count =
        List.length (Check_traits.trait_dictionary_requirements registry func)
      in
      emitf emitter "PValue %s(%s);"
        (func_name func.Check_registry.func_qualified_name)
        (c_params (List.length func.func_params + dictionary_count));
      List.iter
        (fun suffix ->
          emitf emitter "PValue %s(%s);"
            (func_name
               (func.Check_registry.func_qualified_name ^ "__mono_" ^ suffix))
            (c_params (List.length func.func_params + dictionary_count)))
        (clone_suffixes_for emitter func.Check_registry.func_qualified_name);
      emitf emitter "PValue %s(PValue *pia_args, void *pia_env);"
        (function_pointer_name func.Check_registry.func_qualified_name);
      List.iter
        (fun suffix ->
          let clone_name =
            func.Check_registry.func_qualified_name ^ "__mono_" ^ suffix
          in
          if Hashtbl.mem emitter.mono_value_clones clone_name then
            emitf emitter "PValue %s(PValue *pia_args, void *pia_env);"
              (function_pointer_name clone_name))
        (clone_suffixes_for emitter func.Check_registry.func_qualified_name))
    functions
