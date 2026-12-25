(* Ed25519 (RFC 8032) in pure OCaml over the field 2^255 - 19.

   Field elements are 20 limbs of 13 bits in [int64] arrays (little
   endian). Products of two normalized limbs stay below 2^26 and
   column sums below 2^32, so no intermediate overflows [int64].
   Points use extended coordinates; formulas follow the
   Hisil-Wong-Carter-Dawson addition for a = -1. *)

let limb_bits = 13
let fe_limbs = 20
let mask13 = 0x1fffL
let sc_limbs = 40

type fe = int64 array

let fe_make () = Array.make fe_limbs 0L
let fe_copy a = Array.copy a

let limb_at limbs index =
  if index < Array.length limbs then limbs.(index) else 0L

let bytes_to_limbs bytes nlimbs =
  let limbs = Array.make nlimbs 0L in
  for i = 0 to nlimbs - 1 do
    let bit = i * limb_bits in
    let byte_index = bit / 8 in
    let offset = bit mod 8 in
    let low =
      if byte_index < String.length bytes then
        Int64.of_int (Char.code bytes.[byte_index])
      else 0L
    in
    let high =
      if byte_index + 1 < String.length bytes then
        Int64.of_int (Char.code bytes.[byte_index + 1])
      else 0L
    in
    let third =
      if byte_index + 2 < String.length bytes then
        Int64.of_int (Char.code bytes.[byte_index + 2])
      else 0L
    in
    let value =
      Int64.logor
        (Int64.logor
           (Int64.shift_right low offset)
           (Int64.shift_left high (8 - offset)))
        (Int64.shift_left third (16 - offset))
    in
    limbs.(i) <- Int64.logand value mask13
  done;
  limbs

let limbs_to_bytes limbs nbytes =
  let output = Bytes.make nbytes '\000' in
  let accumulator = ref 0L in
  let bits_in = ref 0 in
  let out_index = ref 0 in
  Array.iter
    (fun limb ->
      accumulator := Int64.logor !accumulator (Int64.shift_left limb !bits_in);
      bits_in := !bits_in + limb_bits;
      while !bits_in >= 8 && !out_index < nbytes do
        Bytes.set output !out_index
          (Char.chr (Int64.to_int (Int64.logand !accumulator 0xffL)));
        accumulator := Int64.shift_right_logical !accumulator 8;
        bits_in := !bits_in - 8;
        incr out_index
      done)
    limbs;
  Bytes.to_string output

let prime_bytes =
  let bytes = Bytes.make 32 '\xff' in
  Bytes.set bytes 0 '\xed';
  Bytes.set bytes 31 '\x7f';
  Bytes.to_string bytes

let prime_limbs = bytes_to_limbs prime_bytes fe_limbs
let fe_from_bytes = bytes_to_limbs

let fe_normalize f =
  for _round = 1 to 2 do
    let top = Int64.shift_right f.(fe_limbs - 1) 8 in
    f.(fe_limbs - 1) <- Int64.logand f.(fe_limbs - 1) 0xffL;
    f.(0) <- Int64.add f.(0) (Int64.mul top 19L);
    for i = 0 to fe_limbs - 2 do
      let carry = Int64.shift_right f.(i) limb_bits in
      f.(i) <- Int64.logand f.(i) mask13;
      f.(i + 1) <- Int64.add f.(i + 1) carry
    done;
    let overflow = Int64.shift_right f.(fe_limbs - 1) limb_bits in
    f.(fe_limbs - 1) <- Int64.logand f.(fe_limbs - 1) mask13;
    f.(0) <- Int64.add f.(0) (Int64.mul overflow 608L)
  done

let fe_carry f =
  for i = 0 to fe_limbs - 2 do
    let carry = Int64.shift_right f.(i) limb_bits in
    f.(i) <- Int64.logand f.(i) mask13;
    f.(i + 1) <- Int64.add f.(i + 1) carry
  done;
  f.(fe_limbs - 1) <- Int64.logand f.(fe_limbs - 1) mask13

let fe_compare a b =
  let rec loop i =
    if i < 0 then 0
    else if a.(i) > b.(i) then 1
    else if a.(i) < b.(i) then -1
    else loop (i - 1)
  in
  loop (fe_limbs - 1)

let fe_sub_prime f =
  let borrow = ref 0L in
  for i = 0 to fe_limbs - 1 do
    let subtrahend = Int64.add prime_limbs.(i) !borrow in
    borrow := if f.(i) < subtrahend then 1L else 0L;
    f.(i) <- Int64.sub f.(i) subtrahend
  done

let fe_canonical a =
  let f = fe_copy a in
  let rec loop () =
    fe_normalize f;
    fe_carry f;
    if fe_compare f prime_limbs >= 0 then (
      fe_sub_prime f;
      loop ())
  in
  loop ();
  f

let fe_to_bytes a = limbs_to_bytes (fe_canonical a) 32

let fe_is_zero a =
  let f = fe_canonical a in
  Array.for_all (fun limb -> limb = 0L) f

let fe_ge_prime a =
  let f = fe_copy a in
  fe_normalize f;
  fe_carry f;
  fe_compare f prime_limbs >= 0

let fe_of_int value =
  let f = fe_make () in
  f.(0) <- Int64.of_int value;
  f

let fe_add a b =
  let f = fe_make () in
  for i = 0 to fe_limbs - 1 do
    f.(i) <- Int64.add a.(i) b.(i)
  done;
  f

let fe_sub a b =
  let f = fe_make () in
  for i = 0 to fe_limbs - 1 do
    f.(i) <- Int64.add (Int64.sub a.(i) b.(i)) (Int64.mul prime_limbs.(i) 2L)
  done;
  f

let fe_neg a = fe_sub (fe_make ()) a

let fe_mul a b =
  let a = fe_copy a in
  let b = fe_copy b in
  fe_normalize a;
  fe_normalize b;
  let t = Array.make 39 0L in
  for i = 0 to fe_limbs - 1 do
    for j = 0 to fe_limbs - 1 do
      t.(i + j) <- Int64.add t.(i + j) (Int64.mul a.(i) b.(j))
    done
  done;
  for i = 38 downto fe_limbs do
    t.(i - fe_limbs) <- Int64.add t.(i - fe_limbs) (Int64.mul t.(i) 608L)
  done;
  let f = Array.make fe_limbs 0L in
  for i = 0 to fe_limbs - 1 do
    f.(i) <- t.(i)
  done;
  fe_normalize f;
  fe_carry f;
  f

let fe_sqr a = fe_mul a a

let bit_from_bytes bytes bit =
  let byte = Char.code bytes.[bit / 8] in
  (byte lsr (bit mod 8)) land 1

let fe_pow_bytes a exponent =
  let result = fe_of_int 1 in
  let result = ref result in
  for bit = 254 downto 0 do
    result := fe_sqr !result;
    if bit_from_bytes exponent bit = 1 then result := fe_mul !result a
  done;
  !result

let exponent_bytes low_byte top_byte =
  let bytes = Bytes.make 32 '\xff' in
  Bytes.set bytes 0 (Char.chr low_byte);
  Bytes.set bytes 31 (Char.chr top_byte);
  Bytes.to_string bytes

let fe_inv a =
  let p_minus_2 = fe_to_bytes (fe_sub prime_limbs (fe_of_int 2)) in
  fe_pow_bytes a p_minus_2

let fe_d =
  let numerator = fe_of_int 121665 in
  let denominator = fe_inv (fe_of_int 121666) in
  fe_neg (fe_mul numerator denominator)

let fe_d2 = fe_add fe_d fe_d
let fe_i = fe_pow_bytes (fe_of_int 2) (exponent_bytes 0xfb 0x1f)

let fe_xrecover_raw y =
  let y2 = fe_sqr y in
  let u = fe_sub y2 (fe_of_int 1) in
  let v = fe_add (fe_mul fe_d y2) (fe_of_int 1) in
  let v2 = fe_sqr v in
  let v3 = fe_mul v2 v in
  let v7 = fe_mul (fe_sqr v3) v in
  let uv7 = fe_mul u v7 in
  let x = fe_mul (fe_mul u v3) (fe_pow_bytes uv7 (exponent_bytes 0xfd 0x0f)) in
  let vx2 = fe_mul v (fe_sqr x) in
  if fe_canonical vx2 = fe_canonical u then Some x
  else if fe_canonical vx2 = fe_canonical (fe_neg u) then Some (fe_mul x fe_i)
  else None

let fe_adjust_parity x sign =
  let odd = Int64.to_int (Int64.logand (fe_canonical x).(0) 1L) in
  if odd = sign then x else fe_neg x

type point = fe * fe * fe * fe

let identity : point = (fe_make (), fe_of_int 1, fe_make (), fe_of_int 1)

let point_add (x1, y1, t1, z1) (x2, y2, t2, z2) =
  let a = fe_mul (fe_sub y1 x1) (fe_sub y2 x2) in
  let b = fe_mul (fe_add y1 x1) (fe_add y2 x2) in
  let c = fe_mul (fe_mul t1 t2) fe_d2 in
  let d = fe_mul (fe_mul z1 z2) (fe_of_int 2) in
  let e = fe_sub b a in
  let f = fe_sub d c in
  let g = fe_add d c in
  let h = fe_add b a in
  (fe_mul e f, fe_mul g h, fe_mul e h, fe_mul f g)

let scalar_bit scalar bit =
  if bit < 0 then 0
  else
    Int64.to_int
      (Int64.logand
         (Int64.shift_right_logical
            (limb_at scalar (bit / limb_bits))
            (bit mod limb_bits))
         1L)

(* Constant-time select: scalar_mult runs on secret scalars (the
   signing key a and the nonce r), so the per-bit conditional add must
   not skip work when the bit is 0 — that was a timing oracle for the
   key. Always add, then cmov between the two candidates. *)
let cmov_fe dst src mask =
  for i = 0 to fe_limbs - 1 do
    dst.(i) <-
      Int64.logor
        (Int64.logand mask src.(i))
        (Int64.logand (Int64.lognot mask) dst.(i))
  done

let scalar_mult point scalar =
  let result = ref identity in
  for bit = 254 downto 0 do
    result := point_add !result !result;
    let added = point_add !result point in
    let mask = Int64.neg (Int64.of_int (scalar_bit scalar bit)) in
    let (x, y, t, z) = !result in
    let (ax, ay, at, az) = added in
    let selected = (fe_copy x, fe_copy y, fe_copy t, fe_copy z) in
    let (sx, sy, st, sz) = selected in
    cmov_fe sx ax mask;
    cmov_fe sy ay mask;
    cmov_fe st at mask;
    cmov_fe sz az mask;
    result := selected
  done;
  !result

let base_point =
  let by = fe_mul (fe_of_int 4) (fe_inv (fe_of_int 5)) in
  match fe_xrecover_raw by with
  | Some bx ->
      let bx = fe_adjust_parity bx 0 in
      (bx, by, fe_mul bx by, fe_of_int 1)
  | None -> failwith "Ed25519 base point recovery failed"

let encode_point (x, y, _t, z) =
  let inv_z = fe_inv z in
  let affine_x = fe_mul x inv_z in
  let affine_y = fe_mul y inv_z in
  let bytes = Bytes.of_string (fe_to_bytes affine_y) in
  let odd = Int64.to_int (Int64.logand (fe_canonical affine_x).(0) 1L) in
  if odd = 1 then
    Bytes.set bytes 31 (Char.chr (Char.code (Bytes.get bytes 31) lor 0x80));
  Bytes.to_string bytes

let decode_point encoded =
  if String.length encoded <> 32 then None
  else
    let sign = (Char.code encoded.[31] lsr 7) land 1 in
    let y_bytes = Bytes.of_string encoded in
    Bytes.set y_bytes 31 (Char.chr (Char.code (Bytes.get y_bytes 31) land 0x7f));
    let y = fe_from_bytes (Bytes.to_string y_bytes) fe_limbs in
    if fe_ge_prime y then None
    else
      match fe_xrecover_raw y with
      | None -> None
      | Some x_raw ->
          let x = fe_adjust_parity x_raw sign in
          if sign = 1 && fe_is_zero x then None
          else Some (x, y, fe_mul x y, fe_of_int 1)

let points_equal p q = encode_point p = encode_point q

(* Scalars modulo L = 2^252 + c, in 40 limbs of 13 bits. *)

let l_bytes =
  let parse_hex text =
    let byte_of_pair index =
      let hex_value c =
        let code = Char.code c in
        if c >= '0' && c <= '9' then code - 48
        else if c >= 'a' && c <= 'f' then code - 87
        else if c >= 'A' && c <= 'F' then code - 55
        else failwith "Ed25519: bad hex constant"
      in
      (hex_value text.[index] * 16) + hex_value text.[index + 1]
    in
    let bytes = Bytes.create (String.length text / 2) in
    for i = 0 to Bytes.length bytes - 1 do
      Bytes.set bytes i (Char.chr (byte_of_pair (i * 2)))
    done;
    Bytes.to_string bytes
  in
  let be =
    parse_hex "1000000000000000000000000000000014def9dea2f79cd65812631a5cf5d3ed"
  in
  let le = Bytes.of_string be in
  for i = 0 to 15 do
    let tmp = Bytes.get le i in
    Bytes.set le i (Bytes.get le (31 - i));
    Bytes.set le (31 - i) tmp
  done;
  Bytes.to_string le

let sc_l = bytes_to_limbs l_bytes sc_limbs
let sc_make () = Array.make sc_limbs 0L
let sc_copy = Array.copy

let sc_carry limbs =
  for i = 0 to sc_limbs - 2 do
    let carry = Int64.shift_right limbs.(i) limb_bits in
    limbs.(i) <- Int64.logand limbs.(i) mask13;
    limbs.(i + 1) <- Int64.add limbs.(i + 1) carry
  done;
  limbs.(sc_limbs - 1) <- Int64.logand limbs.(sc_limbs - 1) mask13

let sc_compare a b =
  let rec loop i =
    if i < 0 then 0
    else if a.(i) > b.(i) then 1
    else if a.(i) < b.(i) then -1
    else loop (i - 1)
  in
  loop (sc_limbs - 1)

let sc_sub_raw a b =
  let result = sc_make () in
  let borrow = ref 0L in
  for i = 0 to sc_limbs - 1 do
    let subtrahend = Int64.add b.(i) !borrow in
    let diff = Int64.sub a.(i) subtrahend in
    if Int64.compare diff 0L < 0 then (
      result.(i) <- Int64.add diff 8192L;
      borrow := 1L)
    else (
      result.(i) <- diff;
      borrow := 0L)
  done;
  result

let sc_add_raw a b =
  let result = sc_make () in
  let carry = ref 0L in
  for i = 0 to sc_limbs - 1 do
    let total = Int64.add (Int64.add a.(i) b.(i)) !carry in
    result.(i) <- Int64.logand total mask13;
    carry := Int64.shift_right_logical total limb_bits
  done;
  result

let sc_pow2_252 =
  let limbs = sc_make () in
  limbs.(19) <- 32L;
  limbs

let sc_c =
  let result = sc_sub_raw sc_l sc_pow2_252 in
  sc_carry result;
  result

let sc_mul_raw a b =
  (* No zero-limb skip: loop shape must not depend on secret limbs. *)
  let t = Array.make sc_limbs 0L in
  for i = 0 to sc_limbs - 1 do
    for j = 0 to sc_limbs - 1 - i do
      t.(i + j) <- Int64.add t.(i + j) (Int64.mul a.(i) b.(j))
    done
  done;
  sc_carry t;
  t

let sc_above_252 x =
  Int64.shift_right_logical x.(19) 5 <> 0L
  ||
  let rec loop i =
    i < sc_limbs && ((x.(i) = 0L && loop (i + 1)) || x.(i) <> 0L)
  in
  loop 20

let sc_low_252 x =
  let result = sc_copy x in
  result.(19) <- Int64.logand result.(19) 31L;
  for i = 20 to sc_limbs - 1 do
    result.(i) <- 0L
  done;
  result

let sc_shr_252 x =
  let result = sc_make () in
  for i = 0 to sc_limbs - 21 do
    let low = Int64.shift_right_logical (limb_at x (i + 19)) 5 in
    let high = Int64.shift_left (limb_at x (i + 20)) (limb_bits - 5) in
    result.(i) <- Int64.logand (Int64.logor low high) mask13
  done;
  result

let rec sc_reduce x =
  let x = sc_copy x in
  sc_carry x;
  if not (sc_above_252 x) then
    if sc_compare x sc_l >= 0 then sc_sub_raw x sc_l else x
  else
    let lo = sc_low_252 x in
    let hi = sc_shr_252 x in
    let t = sc_mul_raw hi sc_c in
    let tred = sc_reduce t in
    if sc_compare lo tred >= 0 then sc_sub_raw lo tred
    else sc_sub_raw sc_l (sc_sub_raw tred lo)

let sc_reduce_bytes64 data = sc_reduce (bytes_to_limbs data sc_limbs)

let sc_from_bytes32 data =
  let padded = Bytes.make 64 '\000' in
  Bytes.blit_string data 0 padded 0 (String.length data);
  sc_reduce (bytes_to_limbs (Bytes.to_string padded) sc_limbs)

let sc_addmod a b =
  let sum = sc_add_raw a b in
  if sc_compare sum sc_l >= 0 then sc_sub_raw sum sc_l else sum

let sc_mulmod a b = sc_reduce (sc_mul_raw a b)
let sc_to_bytes32 scalar = limbs_to_bytes scalar 32

let sha512_concat parts =
  let buffer = Buffer.create 256 in
  List.iter (Buffer.add_string buffer) parts;
  Sha512.digest (Buffer.contents buffer)

let check_length expected name value =
  if String.length value <> expected then
    invalid_arg
      ("Ed25519: " ^ name ^ " must be " ^ string_of_int expected ^ " bytes")

let public_key_of_seed seed =
  check_length 32 "seed" seed;
  let hash = Sha512.digest seed in
  let a_bytes = Bytes.of_string (String.sub hash 0 32) in
  Bytes.set a_bytes 0 (Char.chr (Char.code (Bytes.get a_bytes 0) land 248));
  Bytes.set a_bytes 31
    (Char.chr (Char.code (Bytes.get a_bytes 31) land 63 lor 64));
  let scalar = bytes_to_limbs (Bytes.to_string a_bytes) fe_limbs in
  encode_point (scalar_mult base_point scalar)

let expand_seed seed =
  let hash = Sha512.digest seed in
  let a_bytes = Bytes.of_string (String.sub hash 0 32) in
  Bytes.set a_bytes 0 (Char.chr (Char.code (Bytes.get a_bytes 0) land 248));
  Bytes.set a_bytes 31
    (Char.chr (Char.code (Bytes.get a_bytes 31) land 63 lor 64));
  (Bytes.to_string a_bytes, String.sub hash 32 32)

let sign seed msg =
  check_length 32 "seed" seed;
  let a_bytes, prefix = expand_seed seed in
  let public = public_key_of_seed seed in
  let r = sc_reduce_bytes64 (sha512_concat [ prefix; msg ]) in
  let r_point = scalar_mult base_point r in
  let r_encoded = encode_point r_point in
  let k = sc_reduce_bytes64 (sha512_concat [ r_encoded; public; msg ]) in
  let a_scalar = sc_from_bytes32 a_bytes in
  let s = sc_addmod r (sc_mulmod k a_scalar) in
  r_encoded ^ sc_to_bytes32 s

let verify public msg signature =
  if String.length public <> 32 || String.length signature <> 64 then false
  else
    let r_encoded = String.sub signature 0 32 in
    let s_bytes = String.sub signature 32 32 in
    let s = bytes_to_limbs s_bytes sc_limbs in
    let s_reduced = sc_copy s in
    sc_carry s_reduced;
    if sc_compare s_reduced sc_l >= 0 then false
    else
      match (decode_point public, decode_point r_encoded) with
      | Some a_point, Some r_point ->
          let k =
            sc_reduce_bytes64 (sha512_concat [ r_encoded; public; msg ])
          in
          let left = scalar_mult base_point s_reduced in
          let right = point_add r_point (scalar_mult a_point k) in
          points_equal left right
      | _ -> false
