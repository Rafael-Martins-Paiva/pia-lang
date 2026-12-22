type error = { code : string; message : string; span : Span.t }

exception Lexer_error of error

let fail ~code ~message span = raise (Lexer_error { code; message; span })

let operators =
  [
    "...";
    "<<=";
    ">>=";
    "->";
    "==";
    "!=";
    "<=";
    ">=";
    "+=";
    "-=";
    "*=";
    "/=";
    "%=";
    "&=";
    "|=";
    "^=";
    "<<";
    ">>";
    "+";
    "-";
    "*";
    "/";
    "%";
    "<";
    ">";
    "=";
    "::";
    ":";
    ",";
    ".";
    "(";
    ")";
    "[";
    "]";
    "{";
    "}";
    "|";
    "?";
    "^";
    "~";
    "'";
    "&";
  ]

let hex_value = function
  | '0' .. '9' as c -> Char.code c - Char.code '0'
  | 'a' .. 'f' as c -> 10 + Char.code c - Char.code 'a'
  | 'A' .. 'F' as c -> 10 + Char.code c - Char.code 'A'
  | _ -> -1

let span ~file ~line ~column ~offset ~width =
  Span.make ~file ~start_pos:{ offset; line; column }
    ~end_pos:{ offset = offset + width; line; column = column + width }

let decode_escapes ~file ~line ~column ~bytes_mode text =
  let length = String.length text in
  let buffer = Buffer.create length in
  let rec scan index =
    if index >= length then ()
    else
      match text.[index] with
      | '\\' -> (
          let error_span = span ~file ~line ~column ~offset:0 ~width:1 in
          if index + 1 >= length then
            fail ~code:"E_LEX_BAD_ESCAPE"
              ~message:"dangling escape at end of string" error_span;
          let simple output =
            Buffer.add_char buffer output;
            scan (index + 2)
          in
          match text.[index + 1] with
          | 'n' -> simple '\n'
          | 't' -> simple '\t'
          | 'r' -> simple '\r'
          | '0' -> simple '\000'
          | '\\' -> simple '\\'
          | '"' -> simple '"'
          | '\'' -> simple '\''
          | 'x' ->
              if index + 3 >= length then
                fail ~code:"E_LEX_BAD_ESCAPE"
                  ~message:"expected \\xNN hexadecimal escape" error_span;
              let hi = hex_value text.[index + 2] in
              let lo = hex_value text.[index + 3] in
              if hi < 0 || lo < 0 then
                fail ~code:"E_LEX_BAD_ESCAPE"
                  ~message:"expected \\xNN hexadecimal escape" error_span;
              Buffer.add_char buffer (Char.chr ((hi * 16) + lo));
              scan (index + 4)
          | 'u' when not bytes_mode ->
              if index + 3 >= length then
                fail ~code:"E_LEX_BAD_ESCAPE" ~message:"expected \\uNNNN escape"
                  error_span;
              let value = ref 0 in
              for offset = 0 to 3 do
                let digit = hex_value text.[index + 2 + offset] in
                if digit < 0 then
                  fail ~code:"E_LEX_BAD_ESCAPE"
                    ~message:"expected \\uNNNN escape" error_span;
                value := (!value * 16) + digit
              done;
              let codepoint = !value in
              if codepoint < 128 then
                Buffer.add_char buffer (Char.chr codepoint)
              else if codepoint < 2048 then (
                Buffer.add_char buffer (Char.chr (0xC0 lor (codepoint lsr 6)));
                Buffer.add_char buffer
                  (Char.chr (0x80 lor (codepoint land 0x3F))))
              else (
                Buffer.add_char buffer (Char.chr (0xE0 lor (codepoint lsr 12)));
                Buffer.add_char buffer
                  (Char.chr (0x80 lor ((codepoint lsr 6) land 0x3F)));
                Buffer.add_char buffer
                  (Char.chr (0x80 lor (codepoint land 0x3F))));
              scan (index + 6)
          | other ->
              fail ~code:"E_LEX_BAD_ESCAPE"
                ~message:("unknown escape `\\" ^ String.make 1 other ^ "`")
                error_span)
      | other ->
          Buffer.add_char buffer other;
          scan (index + 1)
  in
  scan 0;
  Buffer.contents buffer

let split_fstring ~file ~line ~column contents =
  let length = String.length contents in
  let parts = ref [] in
  let buffer = Buffer.create 32 in
  let flush_literal () =
    if Buffer.length buffer > 0 then (
      parts := (false, Buffer.contents buffer) :: !parts;
      Buffer.clear buffer)
  in
  let error_span = span ~file ~line ~column ~offset:0 ~width:1 in
  let rec scan index =
    if index >= length then ()
    else
      match contents.[index] with
      | '{' when index + 1 < length && contents.[index + 1] = '{' ->
          Buffer.add_char buffer '{';
          scan (index + 2)
      | '}' when index + 1 < length && contents.[index + 1] = '}' ->
          Buffer.add_char buffer '}';
          scan (index + 2)
      | '{' ->
          flush_literal ();
          let rec find_close cursor in_string escape brace_depth =
            if cursor >= length then
              fail ~code:"E_LEX_UNTERMINATED_STRING"
                ~message:"unterminated `{` in f-string" error_span
            else
              let current = contents.[cursor] in
              if in_string then
                if escape then find_close (cursor + 1) true false brace_depth
                else if current = '\\' then
                  find_close (cursor + 1) true false brace_depth
                else if current = '"' then
                  find_close (cursor + 1) false false brace_depth
                else find_close (cursor + 1) true false brace_depth
              else if current = '"' then
                find_close (cursor + 1) true false brace_depth
              else if current = '{' then
                find_close (cursor + 1) false false (brace_depth + 1)
              else if current = '}' then
                if brace_depth = 0 then cursor
                else find_close (cursor + 1) false false (brace_depth - 1)
              else find_close (cursor + 1) false false brace_depth
          in
          let close = find_close (index + 1) false false 0 in
          let raw = String.sub contents (index + 1) (close - index - 1) in
          let trimmed = String.trim raw in
          if trimmed = "" then
            fail ~code:"E_LEX_BAD_ESCAPE" ~message:"empty `{}` in f-string"
              error_span;
          parts := (true, trimmed) :: !parts;
          scan (close + 1)
      | '}' ->
          Buffer.add_char buffer '}';
          scan (index + 1)
      | '\\' when index + 1 < length ->
          let next = contents.[index + 1] in
          let literal =
            match next with
            | 'n' -> '\n'
            | 't' -> '\t'
            | 'r' -> '\r'
            | '\\' -> '\\'
            | '"' -> '"'
            | '{' -> '{'
            | '}' -> '}'
            | other -> other
          in
          Buffer.add_char buffer literal;
          scan (index + 2)
      | other ->
          Buffer.add_char buffer other;
          scan (index + 1)
  in
  scan 0;
  flush_literal ();
  List.rev !parts

let scan_string ~file ~line ~column ~start_index ~source ~bytes_mode ~fstring =
  let length = String.length source in
  let error_span = span ~file ~line ~column ~offset:0 ~width:1 in
  let rec find_close cursor =
    if cursor >= length then
      fail ~code:"E_LEX_UNTERMINATED_STRING"
        ~message:"unterminated string literal" error_span
    else
      match source.[cursor] with
      | '"' -> cursor
      | '\\' -> find_close (cursor + 2)
      | _ -> find_close (cursor + 1)
  in
  let close = find_close start_index in
  let raw = String.sub source start_index (close - start_index) in
  let consumed = close + 1 - start_index + 1 in
  if fstring then
    (Token.FStringLit (split_fstring ~file ~line ~column raw), consumed)
  else
    let decoded = decode_escapes ~file ~line ~column ~bytes_mode raw in
    if bytes_mode then (Token.BytesLit decoded, consumed)
    else (Token.StrLit decoded, consumed)

(* Character literals (`'a'`, `'\n'`, `'\x41'`, `'\u{1F600}'`) are
   told apart from lifetime quotes (`'a` in types): a quote opens
   a char literal only when a single UTF-8 character or an escape
   sequence is immediately followed by the closing quote.
   Malformed escapes and empty literals are hard errors; anything
   else falls back to the lifetime operator token. *)
let scan_char_literal ~file ~line ~column ~source ~start_index =
  let length = String.length source in
  let error_span = span ~file ~line ~column ~offset:0 ~width:1 in
  let bad message =
    fail ~code:"E_LEX_BAD_CHAR" ~message error_span
  in
  let at index =
    if index < length then Some source.[index] else None
  in
  let hex_value c =
    match c with
    | '0' .. '9' -> Char.code c - 48
    | 'a' .. 'f' -> Char.code c - 87
    | 'A' .. 'F' -> Char.code c - 55
    | _ -> -1
  in
  let scalar_ok codepoint =
    codepoint >= 0
    && codepoint <= 0x10FFFF
    && not (codepoint >= 0xD800 && codepoint <= 0xDFFF)
  in
  match at (start_index + 1) with
  | None -> None
  | Some '\'' -> bad "empty char literal"
  | Some '\\' -> (
      let escape_at = start_index + 2 in
      let codepoint, after =
        match at escape_at with
        | Some 'n' -> (10, escape_at + 1)
        | Some 't' -> (9, escape_at + 1)
        | Some 'r' -> (13, escape_at + 1)
        | Some '0' -> (0, escape_at + 1)
        | Some '\\' -> (92, escape_at + 1)
        | Some '\'' -> (39, escape_at + 1)
        | Some '"' -> (34, escape_at + 1)
        | Some 'x' -> (
            match (at (escape_at + 1), at (escape_at + 2)) with
            | Some h1, Some h2
              when hex_value h1 >= 0 && hex_value h2 >= 0 ->
                (hex_value h1 * 16 + hex_value h2, escape_at + 3)
            | _ -> bad "invalid \\x escape in char literal")
        | Some 'u' -> (
            if at (escape_at + 1) <> Some '{' then
              bad "invalid \\u escape in char literal"
            else begin
              let rec digits index acc count =
                match at index with
                | Some '}' when count > 0 ->
                    if scalar_ok acc then (acc, index + 1)
                    else bad "char literal codepoint is not a scalar value"
                | Some c when hex_value c >= 0 ->
                    digits (index + 1) (acc * 16 + hex_value c) (count + 1)
                | _ -> bad "invalid \\u escape in char literal"
              in
              digits (escape_at + 2) 0 0
            end)
        | _ -> bad "invalid escape in char literal"
      in
      match at after with
      | Some '\'' -> Some (after + 1 - start_index, Token.CharLit codepoint)
      | _ -> bad "unterminated char literal")
  | Some first -> (
      let lead = Char.code first in
      let size =
        if lead < 0x80 then 1
        else if lead >= 0xC2 && lead <= 0xDF then 2
        else if lead >= 0xE0 && lead <= 0xEF then 3
        else if lead >= 0xF0 && lead <= 0xF4 then 4
        else 0
      in
      if size = 0 then None
      else if
        start_index + 1 + size >= length
        || source.[start_index + 1 + size] <> '\''
      then None
      else begin
        let mask =
          match size with
          | 1 -> 0x7F
          | 2 -> 0x1F
          | 3 -> 0x0F
          | _ -> 0x07
        in
        let codepoint = ref (lead land mask) in
        let valid = ref true in
        for offset = 1 to size - 1 do
          let byte = Char.code source.[start_index + 1 + offset] in
          if byte < 0x80 || byte > 0xBF then valid := false
          else codepoint := !codepoint * 64 + (byte - 0x80)
        done;
        let minimum =
          match size with 1 -> 0 | 2 -> 0x80 | 3 -> 0x800 | _ -> 0x10000
        in
        if not !valid || !codepoint < minimum || not (scalar_ok !codepoint)
        then bad "invalid char literal encoding"
        else Some (size + 2, Token.CharLit !codepoint)
      end)

let is_ident_start = function
  | 'a' .. 'z' | 'A' .. 'Z' | '_' -> true
  | _ -> false

let is_ident_char = function
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> true
  | _ -> false

let scan_identifier ~source ~start_index =
  let length = String.length source in
  let rec scan_end cursor =
    if cursor < length && is_ident_char source.[cursor] then
      scan_end (cursor + 1)
    else cursor
  in
  let stop = scan_end start_index in
  let word = String.sub source start_index (stop - start_index) in
  (stop - start_index, word)

let scan_number ~file ~line ~column ~source ~start_index =
  let length = String.length source in
  let error_span = span ~file ~line ~column ~offset:0 ~width:1 in
  let rec digits cursor =
    if
      cursor < length
      && match source.[cursor] with '0' .. '9' | '_' -> true | _ -> false
    then digits (cursor + 1)
    else cursor
  in
  (* Radix-prefixed integers: 0x/0X hex and 0b/0B binary, with `_`
     separators. The raw spelling (prefix included) is kept in the
     token; every consumer parses it through Int64.of_string_opt,
     which understands both prefixes. *)
  if
    start_index + 1 < length
    && source.[start_index] = '0'
    && match source.[start_index + 1] with
       | 'x' | 'X' | 'b' | 'B' -> true
       | _ -> false
  then begin
    let binary =
      match source.[start_index + 1] with 'b' | 'B' -> true | _ -> false
    in
    let digit_ok c =
      if binary then (c = '0' || c = '1' || c = '_')
      else
        match c with
        | '0' .. '9' | 'a' .. 'f' | 'A' .. 'F' | '_' -> true
        | _ -> false
    in
    let rec scan cursor =
      if cursor < length && digit_ok source.[cursor] then scan (cursor + 1)
      else cursor
    in
    let stop = scan (start_index + 2) in
    if stop = start_index + 2 then
      fail ~code:"E_LEX_BAD_NUMBER"
        ~message:
          ("malformed "
           ^ (if binary then "binary" else "hexadecimal")
           ^ " integer literal")
        error_span;
    let raw = String.sub source start_index (stop - start_index) in
    (stop - start_index, Token.IntLit raw)
  end
  else begin
    let integer_end = digits start_index in
    let has_dot =
      integer_end + 1 < length
      && source.[integer_end] = '.'
      && match source.[integer_end + 1] with '0' .. '9' -> true | _ -> false
    in
    (* The exponent is recognized with or without a fraction, so
       `1e3` is a float literal just like `1.0e3`. *)
    let mantissa_end =
      if has_dot then digits (integer_end + 1) else integer_end
    in
    let exponent_start = mantissa_end in
    let exponent_end =
      if
        exponent_start < length
        && (source.[exponent_start] = 'e' || source.[exponent_start] = 'E')
      then
        let sign_offset =
          if
            exponent_start + 1 < length
            && (source.[exponent_start + 1] = '+'
               || source.[exponent_start + 1] = '-')
          then 1
          else 0
        in
        if exponent_start + sign_offset + 1 < length then
          match source.[exponent_start + sign_offset + 1] with
          | '0' .. '9' -> digits (exponent_start + sign_offset + 1)
          | _ -> exponent_start
        else exponent_start
      else exponent_start
    in
    if
      exponent_end = exponent_start
      && exponent_start < length
      && (source.[exponent_start] = 'e' || source.[exponent_start] = 'E')
    then
      fail ~code:"E_LEX_BAD_NUMBER"
        ~message:"malformed exponent in float literal" error_span;
    if has_dot || exponent_end > exponent_start then
      let raw = String.sub source start_index (exponent_end - start_index) in
      (exponent_end - start_index, Token.FloatLit raw)
    else
      let raw = String.sub source start_index (integer_end - start_index) in
      (integer_end - start_index, Token.IntLit raw)
  end

let find_attribute_close ~line ~start_index =
  let length = String.length line in
  (* `]` closes the attribute only at depth zero: list parameters such
     as `names=["HOME"]` carry their own brackets. *)
  let rec scan index in_string escape depth =
    if index >= length then None
    else
      let current = line.[index] in
      if in_string then
        if escape then scan (index + 1) true false depth
        else if current = '\\' then scan (index + 1) true true depth
        else if current = '"' then scan (index + 1) false false depth
        else scan (index + 1) true false depth
      else if current = '"' then scan (index + 1) true false depth
      else if current = '[' || current = '(' then
        scan (index + 1) false false (depth + 1)
      else if current = ')' then scan (index + 1) false false (max 0 (depth - 1))
      else if current = ']' then
        if depth = 0 then Some index else scan (index + 1) false false (depth - 1)
      else scan (index + 1) false false depth
  in
  scan start_index false false 0

let find_block_comment_close ~line ~start_index =
  let length = String.length line in
  let rec scan index =
    if index + 1 >= length then None
    else if line.[index] = '*' && line.[index + 1] = '-' then Some index
    else scan (index + 1)
  in
  scan start_index

let lex_line ~file ~line_no ~abs_offset ~contents ~bracket_depth ~column_offset
    ~attribute_pending ~comment_pending =
  let length = String.length contents in
  let tokens = ref [] in
  let bracket_depth = ref bracket_depth in
  let index = ref 0 in
  let column = ref (column_offset + 1) in
  let push kind start_column width =
    let offset = abs_offset + max 0 (start_column - column_offset - 1) in
    tokens :=
      {
        Token.kind;
        span = span ~file ~line:line_no ~column:start_column ~offset ~width;
      }
      :: !tokens
  in
  (* A multiline attribute (`#[privileges(...)]` over several lines)
     resumes here: consume up to its closing `]`, emitting the buffered
     attribute token at its original span, then lex the rest of the
     closing line normally. *)
  (match !attribute_pending with
  | None -> ()
  | Some (buffer, start_line, start_column, start_offset) -> (
      match find_attribute_close ~line:contents ~start_index:0 with
      | None ->
          attribute_pending :=
            Some (buffer ^ " " ^ contents, start_line, start_column, start_offset);
          index := length
      | Some close ->
          let raw = buffer ^ " " ^ String.sub contents 0 close in
          attribute_pending := None;
          tokens :=
            {
              Token.kind = Token.Attribute raw;
              span =
                Span.make ~file
                  ~start_pos:
                    { offset = start_offset; line = start_line; column = start_column }
                  ~end_pos:
                    {
                      offset = abs_offset + close + 1;
                      line = line_no;
                      column = column_offset + close + 2;
                    };
            }
            :: !tokens;
          index := close + 1;
          column := column_offset + 1 + close + 1));
  (* A multiline comment (`*- ... *-`) opened on an earlier line resumes
     here: consume up to its closing delimiter, then lex the rest of the
     closing line normally. *)
  (match !comment_pending with
   | None -> ()
   | Some _ when !index >= length -> ()
   | Some _ -> (
       match find_block_comment_close ~line:contents ~start_index:0 with
       | None -> index := length
       | Some close ->
           comment_pending := None;
           index := close + 2;
           column := column_offset + 1 + close + 2));
  while !index < length do
    let current = contents.[!index] in
    let start_column = !column in
    match current with
    | ' ' | '\t' ->
        incr index;
        incr column
    | '#' when !index + 1 < length && contents.[!index + 1] = '[' ->
        (match find_attribute_close ~line:contents ~start_index:(!index + 2) with
        | Some close ->
            let raw = String.sub contents (!index + 2) (close - (!index + 2)) in
            let consumed = close + 1 - !index in
            push (Token.Attribute raw) start_column consumed;
            index := !index + consumed;
            column := !column + consumed
        | None ->
            let start_offset =
              abs_offset + max 0 (start_column - column_offset - 1)
            in
            attribute_pending :=
              Some
                ( String.sub contents (!index + 2) (length - (!index + 2)),
                  line_no,
                  start_column,
                  start_offset );
            index := length)
    | '\'' -> (
        match
          scan_char_literal ~file ~line:line_no ~column:start_column
            ~source:contents ~start_index:!index
        with
        | Some (consumed, token) ->
            push token start_column consumed;
            index := !index + consumed;
            column := !column + consumed
        | None ->
            push (Token.Op "'") start_column 1;
            incr index;
            incr column)
    | '-' when !index + 1 < length && contents.[!index + 1] = '-' ->
        index := length
    | '*' when !index + 1 < length && contents.[!index + 1] = '-' -> (
        let start_offset =
          abs_offset + max 0 (start_column - column_offset - 1)
        in
        match find_block_comment_close ~line:contents ~start_index:(!index + 2) with
        | Some close ->
            let consumed = close + 2 - !index in
            index := !index + consumed;
            column := !column + consumed
        | None ->
            comment_pending := Some (line_no, start_column, start_offset);
            index := length)
    | '"' ->
        let token, consumed =
          scan_string ~file ~line:line_no ~column:start_column
            ~start_index:(!index + 1) ~source:contents ~bytes_mode:false
            ~fstring:false
        in
        push token start_column consumed;
        index := !index + consumed;
        column := !column + consumed
    | 'b' when !index + 1 < length && contents.[!index + 1] = '"' ->
        let token, consumed =
          scan_string ~file ~line:line_no ~column:start_column
            ~start_index:(!index + 2) ~source:contents ~bytes_mode:true
            ~fstring:false
        in
        push token start_column (consumed + 1);
        index := !index + consumed + 1;
        column := !column + consumed + 1
    | 'f' when !index + 1 < length && contents.[!index + 1] = '"' ->
        let token, consumed =
          scan_string ~file ~line:line_no ~column:start_column
            ~start_index:(!index + 2) ~source:contents ~bytes_mode:false
            ~fstring:true
        in
        push token start_column (consumed + 1);
        index := !index + consumed + 1;
        column := !column + consumed + 1
    | '0' .. '9' ->
        let consumed, token =
          scan_number ~file ~line:line_no ~column:start_column ~source:contents
            ~start_index:!index
        in
        push token start_column consumed;
        index := !index + consumed;
        column := !column + consumed
    | c when is_ident_start c ->
        let consumed, word =
          scan_identifier ~source:contents ~start_index:!index
        in
        let kind =
          if Token.is_keyword word then Token.Keyword word else Token.Ident word
        in
        push kind start_column consumed;
        index := !index + consumed;
        column := !column + consumed
    | _ -> (
        let rec find_operator remaining =
          match remaining with
          | [] -> None
          | op :: rest ->
              let op_length = String.length op in
              if
                op_length <= length - !index
                && String.sub contents !index op_length = op
              then Some op
              else find_operator rest
        in
        match
          find_operator
            (List.stable_sort
               (fun left right ->
                 compare (String.length right) (String.length left))
               operators)
        with
        | Some op -> (
            push (Token.Op op) start_column (String.length op);
            index := !index + String.length op;
            column := !column + String.length op;
            match op with
            | "(" | "[" | "{" -> incr bracket_depth
            | ")" | "]" | "}" -> bracket_depth := max 0 (!bracket_depth - 1)
            | _ -> ())
        | None ->
            fail ~code:"E_LEX_INVALID_CHAR"
              ~message:("invalid character `" ^ String.make 1 current ^ "`")
              (span ~file ~line:line_no ~column:start_column ~offset:abs_offset
                 ~width:1))
  done;
  (List.rev !tokens, !bracket_depth)

let line_indentation ~line_no ~file line =
  let rec scan column =
    if column >= String.length line then None
    else
      match line.[column] with
      | ' ' -> scan (column + 1)
      | '\t' ->
          fail ~code:"E_LEX_INVALID_CHAR"
            ~message:"tab in indentation; use spaces"
            (span ~file ~line:line_no ~column:(column + 1) ~offset:0 ~width:1)
      | '#' when column + 1 < String.length line && line.[column + 1] = '[' ->
          Some column
      | '-' when column + 1 < String.length line && line.[column + 1] = '-' ->
          None
      | '*' when column + 1 < String.length line && line.[column + 1] = '-' ->
          (match
             find_block_comment_close ~line ~start_index:(column + 2)
           with
           | Some _ -> Some column
           | None -> None)
      | _ -> Some column
  in
  match scan 0 with
  | None -> None
  | Some indent ->
      let rest = String.sub line indent (String.length line - indent) in
      if String.trim rest = "" then None else Some (indent, rest)

let lex ~file contents =
  let lines = String.split_on_char '\n' contents in
  let tokens = ref [] in
  let indents = ref [ 0 ] in
  let bracket_depth = ref 0 in
  let abs_offset = ref 0 in
  let attribute_pending = ref None in
  let comment_pending = ref None in
  let push kind line column offset width =
    tokens :=
      { Token.kind; span = span ~file ~line ~column ~offset ~width } :: !tokens
  in
  let append_line_tokens line_tokens =
    tokens := List.rev_append line_tokens !tokens
  in
  let rec process_lines line_no remaining =
    match remaining with
    | [] -> ()
    | raw_line :: rest ->
        let line =
          if
            String.length raw_line > 0
            && raw_line.[String.length raw_line - 1] = '\r'
          then String.sub raw_line 0 (String.length raw_line - 1)
          else raw_line
        in
        let line_start_offset = !abs_offset in
        (if
           !bracket_depth > 0
           || Option.is_some !attribute_pending
           || Option.is_some !comment_pending
         then (
           let was_in_comment = Option.is_some !comment_pending in
           let line_tokens, new_depth =
             lex_line ~file ~line_no ~abs_offset:line_start_offset
               ~contents:line ~bracket_depth:!bracket_depth ~column_offset:0
               ~attribute_pending ~comment_pending
           in
           append_line_tokens line_tokens;
           bracket_depth := new_depth;
           if
             was_in_comment
             && Option.is_none !comment_pending
             && new_depth = 0
             && line_tokens <> []
           then
             push Token.Newline line_no
               (String.length line + 1)
               (line_start_offset + String.length line)
               0)
         else
           match line_indentation ~line_no ~file line with
           | None ->
               (* A leading `*-` that does not close on this line opens a
                  multiline comment: lex the line (discarding tokens) so
                  the pending state is recorded for the following lines. *)
               let trimmed = String.trim line in
               if String.starts_with ~prefix:"*-" trimmed then
                 let _tokens, _depth =
                   lex_line ~file ~line_no ~abs_offset:line_start_offset
                     ~contents:line ~bracket_depth:!bracket_depth
                     ~column_offset:0 ~attribute_pending ~comment_pending
                 in
                 ()
           | Some (indent, rest_of_line) ->
               let current_indent =
                 match !indents with level :: _ -> level | [] -> 0
               in
               if indent > current_indent then (
                 indents := indent :: !indents;
                 push Token.Indent line_no 1 line_start_offset 0)
               else if indent < current_indent then (
                 let rec pop_indents () =
                   match !indents with
                   | level :: remaining_indents when level > indent ->
                       indents := remaining_indents;
                       push Token.Dedent line_no 1 line_start_offset 0;
                       pop_indents ()
                   | _ -> ()
                 in
                 pop_indents ();
                 match !indents with
                 | level :: _ when level <> indent ->
                     fail ~code:"E_PARSE_EXPECTED_DEDENT"
                       ~message:"inconsistent dedent"
                       (span ~file ~line:line_no ~column:1
                          ~offset:line_start_offset ~width:1)
                 | _ -> ());
               let line_tokens, new_depth =
                 lex_line ~file ~line_no
                   ~abs_offset:(line_start_offset + indent)
                   ~contents:rest_of_line ~bracket_depth:0 ~column_offset:indent
                   ~attribute_pending ~comment_pending
               in
               append_line_tokens line_tokens;
               bracket_depth := new_depth;
               if !bracket_depth = 0 then
                 push Token.Newline line_no
                   (String.length line + 1)
                   (line_start_offset + String.length line)
                   0);
        abs_offset := line_start_offset + String.length raw_line + 1;
        process_lines (line_no + 1) rest
  in
  process_lines 1 lines;
  (match !comment_pending with
   | Some (start_line, start_column, start_offset) ->
       fail ~code:"E_LEX_UNTERMINATED_COMMENT"
         ~message:"unterminated `*-` comment"
         (span ~file ~line:start_line ~column:start_column
            ~offset:start_offset ~width:2)
   | None -> ());
  (match !attribute_pending with
  | Some (_, start_line, start_column, start_offset) ->
      fail ~code:"E_PARSE_BAD_ATTRIBUTE"
        ~message:"unterminated `#[...]` attribute"
        (span ~file ~line:start_line ~column:start_column
           ~offset:start_offset ~width:1)
  | None -> ());
  if !bracket_depth > 0 then
    fail ~code:"E_PARSE_UNEXPECTED_TOKEN"
      ~message:"unclosed bracket at end of file"
      (span ~file ~line:1 ~column:1 ~offset:0 ~width:1);
  let rec pop_remaining () =
    match !indents with
    | [ _ ] -> ()
    | _ :: rest ->
        indents := rest;
        push Token.Dedent (List.length lines + 1) 1 !abs_offset 0;
        pop_remaining ()
    | [] -> ()
  in
  pop_remaining ();
  push Token.Eof (List.length lines + 1) 1 !abs_offset 0;
  List.rev !tokens

let lex_or_diagnostic ~file contents =
  match lex ~file contents with
  | tokens -> Ok tokens
  | exception Lexer_error error ->
      Error
        [
          Diagnostic.error ~code:error.code ~message:error.message
            ~span:error.span ();
        ]
