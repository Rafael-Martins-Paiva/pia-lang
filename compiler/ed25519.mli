(** Ed25519 signatures (RFC 8032) over SHA-512, pure OCaml.

    Keys and signatures are raw binary strings: a seed/public key is
    32 bytes and a signature is 64 bytes ([R]byte^32 || [S]byte^32). *)

val public_key_of_seed : string -> string
(** [public_key_of_seed seed] derives the 32-byte public key from a
    32-byte seed. Raises [Invalid_argument] for other lengths. *)

val sign : string -> string -> string
(** [sign seed msg] is the 64-byte Ed25519 signature of [msg]. *)

val verify : string -> string -> string -> bool
(** [verify pubkey msg signature] checks the signature. Malformed
    keys or signatures (wrong length, non-canonical [S], undecodable
    points) return [false] rather than raising. *)
