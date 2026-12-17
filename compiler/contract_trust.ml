type config = {
  roots : (string * string) list;
  revoked_keys : string list;
  revoked_hashes : string list;
  require_signed : bool;
}

type trust_error = { code : string; message : string }

let make_error code message = { code; message }

let read_file path =
  let channel = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in_noerr channel)
    (fun () -> really_input_string channel (in_channel_length channel))

let trim = String.trim

let split_lines contents =
  List.map
    (fun line -> trim (String.map (fun c -> if c = '\t' then ' ' else c) line))
    (String.split_on_char '\n' contents)

let tokens_of_line line =
  List.filter (fun token -> token <> "") (String.split_on_char ' ' line)

let hex_value c =
  let code = Char.code c in
  if c >= '0' && c <= '9' then Some (code - 48)
  else if c >= 'a' && c <= 'f' then Some (code - 87)
  else if c >= 'A' && c <= 'F' then Some (code - 55)
  else None

let decode_hex text =
  if String.length text mod 2 <> 0 then None
  else
    let bytes = Bytes.create (String.length text / 2) in
    let rec loop index =
      if index >= Bytes.length bytes then Some (Bytes.to_string bytes)
      else
        match
          (hex_value text.[index * 2], hex_value text.[(index * 2) + 1])
        with
        | Some high, Some low ->
            Bytes.set bytes index (Char.chr ((high * 16) + low));
            loop (index + 1)
        | _ -> None
    in
    loop 0

let key_id_of_public public =
  String.sub (Sha256.hex public) 0 16

let env_paths variable paths =
  if paths <> [] then paths
  else
    match Sys.getenv_opt variable with
    | None -> []
    | Some value ->
        List.filter
          (fun path -> path <> "")
          (String.split_on_char ':' value)

let load_roots_file path =
  match
    (try Ok (read_file path) with Sys_error message -> Error message)
  with
  | Error message ->
      Error
        (make_error "E_TRUST_CONFIG"
           ("cannot read trust roots `" ^ path ^ "`: " ^ message))
  | Ok contents ->
      let rec loop lines accumulated =
        match lines with
        | [] -> Ok (List.rev accumulated)
        | line :: rest -> (
            match tokens_of_line line with
            | [] | _ :: _ :: _ :: _ when line = "" || String.starts_with ~prefix:"#" line ->
                loop rest accumulated
            | [ key_id; pubkey_hex ] -> (
                match decode_hex pubkey_hex with
                | Some pubkey when String.length pubkey = 32 ->
                    (match List.assoc_opt key_id accumulated with
                    | Some existing when existing <> pubkey ->
                        Error
                          (make_error "E_TRUST_CONFIG"
                             ("conflicting trust root for key `" ^ key_id
                             ^ "` in `" ^ path ^ "`"))
                    | Some _ -> loop rest accumulated
                    | None -> loop rest ((key_id, pubkey) :: accumulated))
                | _ ->
                    Error
                      (make_error "E_TRUST_CONFIG"
                         ("invalid public key for `" ^ key_id ^ "` in `"
                         ^ path ^ "`; expected 64 hex digits")))
            | _ ->
                if line = "" || String.starts_with ~prefix:"#" line then
                  loop rest accumulated
                else
                  Error
                    (make_error "E_TRUST_CONFIG"
                       ("malformed trust root line in `" ^ path
                       ^ "`; expected `<key_id> <pubkey_hex>`")))
      in
      loop (split_lines contents) []

let strip_hash_prefix text =
  if String.starts_with ~prefix:"sha256:" text then
    String.sub text 7 (String.length text - 7)
  else text

let load_revocations_file path =
  match
    (try Ok (read_file path) with Sys_error message -> Error message)
  with
  | Error message ->
      Error
        (make_error "E_TRUST_CONFIG"
           ("cannot read revocations `" ^ path ^ "`: " ^ message))
  | Ok contents ->
      let rec loop lines keys hashes =
        match lines with
        | [] -> Ok (List.rev keys, List.rev hashes)
        | line :: rest -> (
            match tokens_of_line line with
            | [] -> loop rest keys hashes
            | [ "key"; key_id ] -> loop rest (key_id :: keys) hashes
            | [ "hash"; hash ] ->
                loop rest keys (strip_hash_prefix hash :: hashes)
            | _ :: _ when String.starts_with ~prefix:"#" line ->
                loop rest keys hashes
            | _ ->
                Error
                  (make_error "E_TRUST_CONFIG"
                     ("malformed revocation line in `" ^ path
                     ^ "`; expected `key <key_id>` or `hash <sha256>`")))
      in
      loop (split_lines contents) [] []

let load_config ~trust_roots ~trust_revocations ~require_signed =
  let root_paths = env_paths "PIA_TRUST_ROOTS" trust_roots in
  let revoke_paths =
    env_paths "PIA_TRUST_REVOCATIONS" trust_revocations
  in
  let merge_roots results =
    List.fold_left
      (fun accumulated result ->
        match result with
        | Error _ as failure -> failure
        | Ok roots -> (
            match accumulated with
            | Error _ as failure -> failure
            | Ok existing ->
                let merged =
                  List.fold_left
                    (fun merged (key_id, pubkey) ->
                      match List.assoc_opt key_id merged with
                      | Some other when other <> pubkey -> merged
                      | Some _ -> merged
                      | None -> (key_id, pubkey) :: merged)
                    existing roots
                in
                Ok merged))
      (Ok []) results
  in
  match merge_roots (List.map load_roots_file root_paths) with
  | Error _ as failure -> failure
  | Ok roots -> (
      let rec merge_revocations paths keys hashes =
        match paths with
        | [] -> Ok (List.rev keys, List.rev hashes)
        | path :: rest -> (
            match load_revocations_file path with
            | Error _ as failure -> failure
            | Ok (file_keys, file_hashes) ->
                merge_revocations rest (file_keys @ keys) (file_hashes @ hashes))
      in
      match merge_revocations revoke_paths [] [] with
      | Error _ as failure -> failure
      | Ok (revoked_keys, revoked_hashes) ->
          Ok { roots; revoked_keys; revoked_hashes; require_signed })

let find_substring ~from needle haystack =
  let needle_length = String.length needle in
  let haystack_length = String.length haystack in
  let rec loop index =
    if index + needle_length > haystack_length then None
    else if String.sub haystack index needle_length = needle then Some index
    else loop (index + 1)
  in
  if needle_length = 0 then Some from else loop from

let signature_value_span contents value_start =
  let length = String.length contents in
  let rec skip_ws index =
    if index < length then
      match contents.[index] with
      | ' ' | '\t' | '\n' | '\r' -> skip_ws (index + 1)
      | _ -> index
    else index
  in
  let start = skip_ws value_start in
  if start >= length then None
  else
    match contents.[start] with
    | 'n' ->
        if
          start + 4 <= length && String.sub contents start 4 = "null"
        then Some (start, start + 4, true)
        else None
    | '{' ->
        let rec scan index depth in_string escaped =
          if index >= length then None
          else
            let c = contents.[index] in
            if in_string then
              if escaped then scan (index + 1) depth true false
              else if c = '\\' then scan (index + 1) depth true true
              else if c = '"' then scan (index + 1) depth false false
              else scan (index + 1) depth true false
            else if c = '"' then scan (index + 1) depth true false
            else if c = '{' then scan (index + 1) (depth + 1) false false
            else if c = '}' then
              if depth = 1 then Some (index + 1)
              else scan (index + 1) (depth - 1) false false
            else scan (index + 1) depth false false
        in
        (match scan start 0 false false with
        | Some finish -> Some (start, finish, false)
        | None -> None)
    | _ -> None

let field_string obj name =
  match Json.get name obj with Some value -> Json.as_string value | None -> None

let verify_contents config ~path ~contents =
  let contents =
    if
      String.length contents > 0
      && contents.[String.length contents - 1] = '\n'
    then String.sub contents 0 (String.length contents - 1)
    else contents
  in
  let parsed =
    try Ok (Json.parse contents)
    with Json.Parse_error message -> Error message
  in
  match parsed with
  | Error message ->
      Error
        (make_error "E_TRUST_SIGNATURE"
           ("invalid contract json in `" ^ path ^ "`: " ^ message))
  | Ok json -> (
      let module_object =
        match Json.get "module" json with Some value -> value | None -> Json.Null
      in
      let module_name =
        Option.value ~default:"?" (field_string module_object "name")
      in
      let module_hash =
        Option.value ~default:"" (field_string module_object "hash")
      in
      let bare_hash = strip_hash_prefix module_hash in
      if List.mem bare_hash config.revoked_hashes then
        Error
          (make_error "E_TRUST_REVOKED"
             ("contract `" ^ module_name ^ "` revoked by hash " ^ module_hash))
      else
        let field = "\"provenance_signature\":" in
        let first = find_substring ~from:0 field contents in
        let second =
          match first with
          | Some index -> find_substring ~from:(index + 1) field contents
          | None -> None
        in
        match (first, second) with
        | Some _, Some _ ->
            Error
              (make_error "E_TRUST_SIGNATURE"
                 ("multiple provenance_signature fields in `" ^ path ^ "`"))
        | None, _ ->
            if config.roots <> [] || config.require_signed then
              Error
                (make_error "E_TRUST_UNSIGNED_CONTRACT"
                   ("contract `" ^ module_name
                  ^ "` has no provenance signature but a verified signature \
                     is required (trust roots configured or strict mode)"))
            else Ok ()
        | Some index, None -> (
            let value_start = index + String.length field in
            match signature_value_span contents value_start with
            | None ->
                Error
                  (make_error "E_TRUST_SIGNATURE"
                     ("malformed provenance_signature in `" ^ path ^ "`"))
            | Some (span_start, span_end, is_null) ->
                if is_null then
                  if config.roots <> [] || config.require_signed then
                    Error
                      (make_error "E_TRUST_UNSIGNED_CONTRACT"
                         ("contract `" ^ module_name
                        ^ "` is unsigned but a verified signature is \
                           required (trust roots configured or strict mode)"))
                  else Ok ()
                else
                  let span_text =
                    String.sub contents span_start (span_end - span_start)
                  in
                  let signature_json =
                    try Ok (Json.parse span_text)
                    with Json.Parse_error message -> Error message
                  in
                  (match signature_json with
                  | Error message ->
                      Error
                        (make_error "E_TRUST_SIGNATURE"
                           ("malformed provenance signature object in `" ^ path
                           ^ "`: " ^ message))
                  | Ok signature_object -> (
                      let algorithm =
                        field_string signature_object "algorithm"
                      in
                      let key_id = field_string signature_object "key_id" in
                      let signature_hex =
                        field_string signature_object "signature"
                      in
                      match (algorithm, key_id, signature_hex) with
                      | Some "ed25519", Some key_id, Some signature_hex -> (
                          if List.mem key_id config.revoked_keys then
                            Error
                              (make_error "E_TRUST_REVOKED"
                                 ("signing key `" ^ key_id
                                ^ "` for contract `" ^ module_name
                                ^ "` is revoked"))
                          else if config.roots = [] then
                            if config.require_signed then
                              Error
                                (make_error "E_TRUST_UNSIGNED_CONTRACT"
                                   ("contract `" ^ module_name
                                  ^ "` is signed by `" ^ key_id
                                  ^ "` but strict mode requires configured \
                                     trust roots to verify it against"))
                            else Ok ()
                          else
                            match List.assoc_opt key_id config.roots with
                            | None ->
                                Error
                                  (make_error "E_TRUST_UNTRUSTED_KEY"
                                     ("contract `" ^ module_name
                                    ^ "` signed by untrusted key `" ^ key_id
                                    ^ "` (not in trust roots)"))
                            | Some public -> (
                                match decode_hex signature_hex with
                                | Some signature
                                  when String.length signature = 64 ->
                                    let unsigned =
                                      String.sub contents 0 span_start
                                      ^ "null"
                                      ^
                                      String.sub contents span_end
                                        (String.length contents - span_end)
                                    in
                                    if Ed25519.verify public unsigned signature
                                    then Ok ()
                                    else
                                      Error
                                        (make_error "E_TRUST_SIGNATURE"
                                           ("invalid Ed25519 signature on \
                                             contract `" ^ module_name ^ "`"))
                                | _ ->
                                    Error
                                      (make_error "E_TRUST_SIGNATURE"
                                         ("malformed signature encoding in `"
                                         ^ path ^ "`"))))
                      | _ ->
                          Error
                            (make_error "E_TRUST_SIGNATURE"
                               ("unsupported provenance signature in `" ^ path
                               ^ "`; expected ed25519 algorithm, key_id, \
                                  signature"))))))

let read_seed_file path =
  match
    (try Ok (read_file path) with Sys_error message -> Error message)
  with
  | Error message ->
      Error
        (make_error "E_TRUST_CONFIG"
           ("cannot read signing key `" ^ path ^ "`: " ^ message))
  | Ok contents ->
      let tokens =
        List.filter
          (fun token -> token <> "")
          (String.split_on_char ' '
             (String.map (fun c -> if c = '\n' || c = '\t' || c = '\r' then ' ' else c) contents))
      in
      let hex =
        match tokens with
        | [ _label; hex ] -> Some hex
        | [ hex ] -> Some hex
        | _ -> None
      in
      (match hex with
      | Some hex -> (
          match decode_hex hex with
          | Some seed when String.length seed = 32 -> Ok seed
          | _ ->
              Error
                (make_error "E_TRUST_CONFIG"
                   ("signing key `" ^ path
                  ^ "` must hold a 32-byte seed as 64 hex digits")))
      | None ->
          Error
            (make_error "E_TRUST_CONFIG"
               ("signing key `" ^ path
              ^ "` must hold a 32-byte seed as 64 hex digits")))

let random_seed () =
  let channel = open_in_bin "/dev/urandom" in
  Fun.protect
    ~finally:(fun () -> close_in_noerr channel)
    (fun () -> really_input_string channel 32)
