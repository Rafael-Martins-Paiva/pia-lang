open Harness

let from_hex text =
  let nibble c =
    let code = Char.code c in
    if c >= '0' && c <= '9' then code - 48
    else if c >= 'a' && c <= 'f' then code - 87
    else if c >= 'A' && c <= 'F' then code - 55
    else failwith "test: bad hex"
  in
  let bytes = Bytes.create (String.length text / 2) in
  for i = 0 to Bytes.length bytes - 1 do
    Bytes.set bytes i
      (Char.chr ((nibble text.[i * 2] * 16) + nibble text.[(i * 2) + 1]))
  done;
  Bytes.to_string bytes

let test_sha512 () =
  check_string "sha512 known vector (empty)"
    "cf83e1357eefb8bdf1542850d66d8007d620e4050b5715dc83f4a921d36ce9ce47d0d13c5d85f2b0ff8318d2877eec2f63b931bd47417a81a538327af927da3e"
    (Pia__Sha512.hex "");
  check_string "sha512 known vector (abc)"
    "ddaf35a193617abacc417349ae20413112e6fa4e89a97ea20a9eeee64b55d39a2192992a274fc1a836ba3c23a3feebbd454d4423643ce80e2a9ac94fa54ca49f"
    (Pia__Sha512.hex "abc")

let test_ed25519 () =
  (* RFC 8032 TEST 1: empty message. *)
  let seed =
    from_hex
      "9d61b19deffd5a60ba844af492ec2cc44449c5697b326919703bac031cae7f60"
  in
  let public =
    from_hex
      "d75a980182b10ab7d54bfed3c964073a0ee172f3daa62325af021a68f707511a"
  in
  let signature =
    from_hex
      "e5564300c360ac729086e2cc806e828a84877f1eb8e5d974d873e065224901555fb8821590a33bacc61e39701cf9b46bd25bf5f0595bbe24655141438e7a100b"
  in
  check_string "ed25519 public key RFC8032 TEST 1"
    "d75a980182b10ab7d54bfed3c964073a0ee172f3daa62325af021a68f707511a"
    (let hex = Buffer.create 64 in
     String.iter
       (fun byte ->
         Buffer.add_string hex (Printf.sprintf "%02x" (Char.code byte)))
       (Pia__Ed25519.public_key_of_seed seed);
     Buffer.contents hex);
  check "ed25519 verify RFC8032 TEST 1"
    (Pia__Ed25519.verify public "" signature);
  check "ed25519 verify rejects wrong message"
    (not (Pia__Ed25519.verify public "x" signature));
  let tampered = Bytes.of_string signature in
  Bytes.set tampered 63
    (Char.chr (Char.code (Bytes.get tampered 63) lxor 1));
  check "ed25519 verify rejects tampered signature"
    (not (Pia__Ed25519.verify public "" (Bytes.to_string tampered)));
  check "ed25519 verify rejects short signature"
    (not (Pia__Ed25519.verify public "" (String.sub signature 0 32)));
  check "ed25519 verify rejects short public key"
    (not (Pia__Ed25519.verify (String.sub public 0 16) "" signature));
  let seed2 =
    from_hex
      "4ccd089b28ff96da9db6c346ec114e0f5b8a319f35aba624da8cf6ed4fb8a6fb"
  in
  let public2 =
    from_hex
      "3d4017c3e843895a92b70aa74d1b7ebc9c982ccf2ec4968cc0cd55f12af4660c"
  in
  check_string "ed25519 public key RFC8032 TEST 2"
    "3d4017c3e843895a92b70aa74d1b7ebc9c982ccf2ec4968cc0cd55f12af4660c"
    (let hex = Buffer.create 64 in
     String.iter
       (fun byte ->
         Buffer.add_string hex (Printf.sprintf "%02x" (Char.code byte)))
       (Pia__Ed25519.public_key_of_seed seed2);
     Buffer.contents hex);
  let own_signature = Pia__Ed25519.sign seed2 "pia contract" in
  check "ed25519 sign/verify round-trip"
    (Pia__Ed25519.verify public2 "pia contract" own_signature);
  check "ed25519 round-trip rejects other key"
    (not (Pia__Ed25519.verify public "pia contract" own_signature))

let () = Harness.finish [ test_sha512; test_ed25519 ]
