let attribute_name raw =
  let trimmed = String.trim raw in
  match String.index_opt trimmed '(' with
  | None -> (String.lowercase_ascii trimmed, "")
  | Some open_paren ->
      let name =
        String.sub trimmed 0 open_paren |> String.trim |> String.lowercase_ascii
      in
      let rest =
        String.sub trimmed (open_paren + 1)
          (String.length trimmed - open_paren - 1)
      in
      let payload_raw =
        if String.length rest > 0 && rest.[String.length rest - 1] = ')' then
          String.sub rest 0 (String.length rest - 1)
        else rest
      in
      (name, payload_raw)

let split_payload raw =
  let length = String.length raw in
  let rec scan index in_string escape depth accumulated start =
    if index >= length then
      let last = String.trim (String.sub raw start (index - start)) in
      List.rev (if last = "" then accumulated else last :: accumulated)
    else
      let current = raw.[index] in
      if in_string then
        if escape then scan (index + 1) true false depth accumulated start
        else if current = '\\' then
          scan (index + 1) true false depth accumulated start
        else if current = '"' then
          scan (index + 1) false false depth accumulated start
        else scan (index + 1) true false depth accumulated start
      else if current = '"' then
        scan (index + 1) true false depth accumulated start
      else if current = '(' || current = '[' then
        scan (index + 1) false false (depth + 1) accumulated start
      else if current = ')' || current = ']' then
        scan (index + 1) false false (max 0 (depth - 1)) accumulated start
      else if current = ',' && depth = 0 then
        let piece = String.trim (String.sub raw start (index - start)) in
        scan (index + 1) false false depth
          (if piece = "" then accumulated else piece :: accumulated)
          (index + 1)
      else scan (index + 1) false false depth accumulated start
  in
  scan 0 false false 0 [] 0
