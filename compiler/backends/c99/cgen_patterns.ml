module type S = sig
  type emitter

  val temp : emitter -> string -> string
  val emit : emitter -> string -> unit
  val literal_string : emitter -> string -> string
end

module Make (P : S) = struct
  let temp = P.temp
  let emit = P.emit
  let emitf emitter format = Printf.ksprintf (P.emit emitter) format
  let local_name = Cgen_names.local_name
  let c_string = Cgen_names.c_string
  let c_bytes = Cgen_names.c_bytes
  let clean_number = Cgen_names.clean_number
  let constructor_short = Cgen_names.constructor_short

  let find_in table name =
    if Hashtbl.mem table name then Some (Hashtbl.find table name) else None

  let rec emit_pattern emitter registry scrut pattern success =
    match pattern with
    | Ast.AnyPattern -> success ()
    | Ast.VariablePattern name ->
        let cell = local_name name in
        emitf emitter "PValue *%s = pia_alloc();" cell;
        emitf emitter "*%s = %s;" cell scrut;
        emitf emitter "pia_gc_write_barrier(%s, sizeof(PValue));" cell;
        success ()
    | Ast.LiteralPattern literal ->
        let literal_value =
          match literal with
          | Ast.BoolLiteral value ->
              let result = temp emitter "pattern" in
              emitf emitter "PValue %s = pia_bool(%d);" result
                (if value then 1 else 0);
              result
          | Ast.IntLiteral raw ->
              let result = temp emitter "pattern" in
              emitf emitter "PValue %s = pia_int(%s);" result
                (Check_types.render_integer_literal raw);
              result
          | Ast.FloatLiteral raw ->
              let result = temp emitter "pattern" in
              emitf emitter "PValue %s = pia_float(%s);" result
                (clean_number raw);
              result
          | Ast.CharLiteral codepoint ->
              let result = temp emitter "pattern" in
              emitf emitter "PValue %s = pia_int(%d);" result codepoint;
              result
          | Ast.StringLiteral value -> P.literal_string emitter value
          | Ast.BytesLiteral value ->
              let result = temp emitter "pattern" in
              emitf emitter "PValue %s = pia_bytes_len(%s, %d);" result
                (c_bytes value) (String.length value);
              result
          | Ast.UnitLiteral ->
              let result = temp emitter "pattern" in
              emitf emitter "PValue %s = pia_unit();" result;
              result
        in
        emitf emitter "if (pia_equal(%s, %s)) {" scrut literal_value;
        success ();
        emit emitter "}"
    | Ast.ConstructorNamedPattern _ ->
        Check_error.fail ~code:"E_MATCH_PATTERN"
          ~message:"named payload patterns must be checked before C generation"
          ()
    | Ast.ConstructorPattern (name, nested) ->
        let short_name = constructor_short name in
        let constructor =
          if name = "Some" || name = "None" || name = "Ok" || name = "Err" then
            None
          else find_in registry.Check_registry.constructors name
        in
        let kind =
          match name with
          | "Some" | "None" | "Ok" | "Err" -> `Enum
          | _ -> (
              match constructor with
              | Some
                  {
                    Check_patterns.ctor_kind = Check_patterns.RecordConstructor;
                    _;
                  } ->
                  `Record
              | Some
                  {
                    Check_patterns.ctor_kind = Check_patterns.EnumConstructor;
                    _;
                  } ->
                  `Enum
              | Some
                  {
                    Check_patterns.ctor_kind =
                      Check_patterns.ExceptionConstructor;
                    _;
                  } ->
                  `Exception
              | None ->
                  Check_error.fail ~code:"E_MATCH_PATTERN_CONSTRUCTOR"
                    ~message:("unknown constructor in pattern `" ^ name ^ "`")
                    ())
        in
        let tag =
          match kind with
          | `Record -> "P_RECORD"
          | `Exception -> "P_EXCEPTION"
          | `Enum -> "P_ENUM"
        in
        let expected_name =
          match (kind, constructor) with
          | `Record, Some { Check_patterns.ctor_short_name; _ } ->
              ctor_short_name
          | _ -> short_name
        in
        let count_check =
          match nested with
          | [] -> ""
          | _ ->
              Printf.sprintf " && %s.item_count == %d" scrut
                (List.length nested)
        in
        emitf emitter "if (%s.tag == %s && strcmp(%s.name, %s) == 0%s) {" scrut
          tag scrut (c_string expected_name) count_check;
        let rec emit_nested index remaining =
          match remaining with
          | [] -> success ()
          | pattern :: rest ->
              let nested_scut = Printf.sprintf "%s.items[%d]" scrut index in
              emit_pattern emitter registry nested_scut pattern (fun () ->
                  emit_nested (index + 1) rest)
        in
        emit_nested 0 nested;
        emit emitter "}"
    | Ast.ListPattern nested ->
        let rest_name, prefix =
          match List.rev nested with
          | Ast.RestPattern name :: reversed_prefix ->
              (Some name, List.rev reversed_prefix)
          | _ -> (None, nested)
        in
        let prefix_length = List.length prefix in
        let comparison = match rest_name with None -> "==" | Some _ -> ">=" in
        emitf emitter "if (%s.tag == P_LIST && %s.item_count %s %d) {" scrut
          scrut comparison prefix_length;
        let rec emit_nested index remaining =
          match remaining with
          | [] -> (
              match rest_name with
              | None -> success ()
              | Some name ->
                  let cell = local_name name in
                  emitf emitter "PValue *%s = pia_alloc();" cell;
                  emitf emitter "*%s = pia_list_rest(%s, %d);" cell scrut
                    prefix_length;
                  emitf emitter "pia_gc_write_barrier(%s, sizeof(PValue));" cell;
                  success ())
          | pattern :: rest ->
              let nested_scut = Printf.sprintf "%s.items[%d]" scrut index in
              emit_pattern emitter registry nested_scut pattern (fun () ->
                  emit_nested (index + 1) rest)
        in
        emit_nested 0 prefix;
        emit emitter "}"
    | Ast.RestPattern _ ->
        Check_error.fail ~code:"E_MATCH_PATTERN"
          ~message:"rest pattern is only valid inside list patterns" ()
    | Ast.TuplePattern nested ->
        emitf emitter "if (%s.tag == P_TUPLE && %s.item_count == %d) {" scrut
          scrut (List.length nested);
        let rec emit_nested index remaining =
          match remaining with
          | [] -> success ()
          | pattern :: rest ->
              let nested_scut = Printf.sprintf "%s.items[%d]" scrut index in
              emit_pattern emitter registry nested_scut pattern (fun () ->
                  emit_nested (index + 1) rest)
        in
        emit_nested 0 nested;
        emit emitter "}"
    | Ast.OrPattern (left, right) ->
        let matched = temp emitter "or_matched" in
        emitf emitter "int %s = 0;" matched;
        let emit_alternative pattern =
          emitf emitter "if (!%s) {" matched;
          emit_pattern emitter registry scrut pattern (fun () ->
              emitf emitter "%s = 1;" matched);
          emit emitter "}"
        in
        emit_alternative left;
        emit_alternative right;
        emitf emitter "if (%s) {" matched;
        success ();
        emit emitter "}"
end
