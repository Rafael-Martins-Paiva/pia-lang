(** Ed25519 provenance signatures for `.piai` contracts, trust roots,
    and revocation lists.

    A signed contract carries
    ["provenance_signature":\{"algorithm":"ed25519","key_id":...,"signature":...\}]
    over the exact rendered contract bytes with the signature field
    rendered as [null]. A trust-roots file lists
    [<key_id> <pubkey_hex>] lines; a revocations file lists
    [key <key_id>] and [hash <sha256_hex>] lines. *)

type config = {
  roots : (string * string) list;
  revoked_keys : string list;
  revoked_hashes : string list;
  require_signed : bool;
}

type trust_error = { code : string; message : string }

val load_config :
  trust_roots:string list ->
  trust_revocations:string list ->
  require_signed:bool ->
  (config, trust_error) result
(** Loads trust roots/revocations from the given files. When a list is
    empty, the [PIA_TRUST_ROOTS] / [PIA_TRUST_REVOCATIONS] environment
    variables are consulted instead (colon-separated paths).
    [require_signed] (strict mode) makes an unsigned contract — or a
    contract signed with no roots configured to verify it against — an
    error even when no roots were supplied. *)

val without_provenance : Json.t -> Json.t
val with_provenance : Json.t -> Json.t -> Json.t

val verify_contents :
  config -> path:string -> contents:string -> (unit, trust_error) result
(** Verifies one contract's provenance signature (when trust roots are
    configured, or in strict mode via [require_signed], a signature by
    a rooted, non-revoked key is required and checked) and revocation
    status. *)

val key_id_of_public : string -> string
(** The 16-hex-digit key identifier for a raw public key. *)

val read_seed_file : string -> (string, trust_error) result
(** Reads a 32-byte Ed25519 seed from a file holding 64 hex digits
    (an optional leading [ED25519-SEED] label token is allowed). *)

val random_seed : unit -> string
(** 32 bytes from the OS randomness source. *)
