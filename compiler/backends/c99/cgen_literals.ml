module type S = sig
  type emitter

  val temp : emitter -> string -> string
  val emit : emitter -> string -> unit
end

module Make (P : S) = struct
  let temp = P.temp
  let emitf emitter format = Printf.ksprintf (P.emit emitter) format

  let literal_string emitter value =
    let result = temp emitter "string" in
    emitf emitter "PValue %s = pia_str_lit(%s, %d);" result
      (Cgen_names.c_string value)
      (String.length value);
    result

  let gen_literal emitter literal =
    let result = temp emitter "literal" in
    match literal with
    | Ast.BoolLiteral value ->
        emitf emitter "PValue %s = pia_bool(%d);" result
          (if value then 1 else 0);
        result
    | Ast.IntLiteral raw ->
        let value = Check_types.render_integer_literal raw in
        emitf emitter "PValue %s = pia_int(%s);" result value;
        result
    | Ast.FloatLiteral raw ->
        emitf emitter "PValue %s = pia_float(%s);" result
          (Cgen_names.clean_number raw);
        result
    | Ast.CharLiteral codepoint ->
        emitf emitter "PValue %s = pia_int(%d);" result codepoint;
        result
    | Ast.StringLiteral value ->
        emitf emitter "PValue %s = pia_str_lit(%s, %d);" result
          (Cgen_names.c_string value)
          (String.length value);
        result
    | Ast.BytesLiteral value ->
        emitf emitter "PValue %s = pia_bytes_len(%s, %d);" result
          (Cgen_names.c_bytes value) (String.length value);
        result
    | Ast.UnitLiteral ->
        emitf emitter "PValue %s = pia_unit();" result;
        result
end
