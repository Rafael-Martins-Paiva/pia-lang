# std_crypto_kdf

Checked Pia contract for `stdlib/std_crypto_kdf.pia`.

## argon2id

```pia
(str, str, int, int, int) -> result[str, std_crypto_error::CryptoError]
```

Argon2id (via libsodium crypto_pwhash when available):
salt must be 16 bytes; opslimit/memlimit are passed through to
the library (typical interactive values: ops=2, mem=64MiB).
Argon2id (libsodium when available): 16-byte salt, caller ops/memory limits; Err(LibraryUnavailable) without libsodium.

## derive_key

```pia
(str, str, int) -> result[str, std_crypto_error::CryptoError]
```

pbkdf2_sha256 with a 32-byte output.

## hash_password

```pia
(str, int) -> result[str, std_crypto_error::CryptoError]
```

Iteration counts are capped well below the denial-of-service
range: `verify_password` takes the count from the (possibly
attacker-supplied) encoded string, so an unbounded value there
is a CPU exhaustion vector at login endpoints.
Encode a password hash as pbkdf2-sha256$iterations$salt_hex$dk_hex (iterations 1..2000000).

## hkdf

```pia
(str, str, str, int) -> result[str, std_crypto_error::CryptoError]
```

HKDF (RFC 5869): extract with HMAC(salt, ikm), expand in
32-byte blocks T(i) = HMAC(PRK, T(i-1) || info || i).
HKDF-SHA256 (RFC 5869) expand to length bytes (1..8160, else Err(InvalidLength)).

## pbkdf2_sha256

```pia
(str, str, int, int) -> result[str, std_crypto_error::CryptoError]
```

PBKDF2-HMAC-SHA256 derived key of dklen bytes.

## verify_password

```pia
(str, str) -> bool
```

Constant-time verify against hash_password output; false on malformed encodings.

## Contract

```json
{"schema_version":"0.1","module":{"name":"std_crypto_kdf","version":"0.1.0","origin":"stdlib/std_crypto_kdf.pia","package":null,"hash":"sha256:2b367bc8ca819dfa459025e8c6fc1e27892f9beb5adc02fc18b29928a44607d4","provenance_signature":null,"trust_root":null,"allowlist":[],"policy":{"no_expose_all":false,"no_expose_all_in_release":false,"require_trusted_imports":false,"no_ambient_capabilities":false,"no_dynamic_eval":false,"extra":[]}},"module_cap_ceiling":["crypto","rng"],"module_effects":["crypto","fail","rng"],"module_privileges":[{"name":"crypto.decrypt","params":[]},{"name":"crypto.encrypt","params":[]},{"name":"crypto.hash","params":[]},{"name":"crypto.kdf","params":[]},{"name":"crypto.key_exchange","params":[]},{"name":"crypto.mac","params":[]},{"name":"crypto.sign","params":[]},{"name":"crypto.verify","params":[]},{"name":"rng.bytes","params":[]}],"trust":[],"exposed_items":[{"kind":"function","name":"argon2id","extern":null,"type_signature":"(str, str, int, int, int) -> result[str, std_crypto_error::CryptoError]","return_type":{"kind":"result","ok":{"kind":"str"},"error":{"kind":"named","name":"std_crypto_error::CryptoError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"password","type":{"kind":"str"},"has_default":false,"default":null},{"name":"salt","type":{"kind":"str"},"has_default":false,"default":null},{"name":"out_len","type":{"kind":"int"},"has_default":false,"default":null},{"name":"opslimit","type":{"kind":"int"},"has_default":false,"default":null},{"name":"memlimit","type":{"kind":"int"},"has_default":false,"default":null}],"required_cap":["crypto"],"caller_required_cap":["crypto"],"module_cap_ceiling":["crypto","rng"],"effects":["crypto"],"caller_required_effect":["crypto"],"effect_module_ceiling":["crypto","fail","rng"],"privileges":[{"name":"crypto.kdf","params":[]}],"caller_required_privileges":[{"name":"crypto.kdf","params":[]}],"module_privilege_ceiling":[{"name":"crypto.decrypt","params":[]},{"name":"crypto.encrypt","params":[]},{"name":"crypto.hash","params":[]},{"name":"crypto.kdf","params":[]},{"name":"crypto.key_exchange","params":[]},{"name":"crypto.mac","params":[]},{"name":"crypto.sign","params":[]},{"name":"crypto.verify","params":[]},{"name":"rng.bytes","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_crypto_kdf.pia","hash":"sha256:2b367bc8ca819dfa459025e8c6fc1e27892f9beb5adc02fc18b29928a44607d4"},{"kind":"function","name":"derive_key","extern":null,"type_signature":"(str, str, int) -> result[str, std_crypto_error::CryptoError]","return_type":{"kind":"result","ok":{"kind":"str"},"error":{"kind":"named","name":"std_crypto_error::CryptoError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"password","type":{"kind":"str"},"has_default":false,"default":null},{"name":"salt","type":{"kind":"str"},"has_default":false,"default":null},{"name":"iterations","type":{"kind":"int"},"has_default":false,"default":null}],"required_cap":["crypto"],"caller_required_cap":["crypto"],"module_cap_ceiling":["crypto","rng"],"effects":["crypto"],"caller_required_effect":["crypto"],"effect_module_ceiling":["crypto","fail","rng"],"privileges":[{"name":"crypto.kdf","params":[]}],"caller_required_privileges":[{"name":"crypto.kdf","params":[]}],"module_privilege_ceiling":[{"name":"crypto.decrypt","params":[]},{"name":"crypto.encrypt","params":[]},{"name":"crypto.hash","params":[]},{"name":"crypto.kdf","params":[]},{"name":"crypto.key_exchange","params":[]},{"name":"crypto.mac","params":[]},{"name":"crypto.sign","params":[]},{"name":"crypto.verify","params":[]},{"name":"rng.bytes","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_crypto_kdf.pia","hash":"sha256:2b367bc8ca819dfa459025e8c6fc1e27892f9beb5adc02fc18b29928a44607d4"},{"kind":"function","name":"hash_password","extern":null,"type_signature":"(str, int) -> result[str, std_crypto_error::CryptoError]","return_type":{"kind":"result","ok":{"kind":"str"},"error":{"kind":"named","name":"std_crypto_error::CryptoError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"password","type":{"kind":"str"},"has_default":false,"default":null},{"name":"iterations","type":{"kind":"int"},"has_default":true,"default":{"kind":"int","value":"600000"}}],"required_cap":["crypto","rng"],"caller_required_cap":["crypto","rng"],"module_cap_ceiling":["crypto","rng"],"effects":["crypto","rng"],"caller_required_effect":["crypto","rng"],"effect_module_ceiling":["crypto","fail","rng"],"privileges":[{"name":"crypto.kdf","params":[]},{"name":"rng.bytes","params":[]}],"caller_required_privileges":[{"name":"crypto.kdf","params":[]},{"name":"rng.bytes","params":[]}],"module_privilege_ceiling":[{"name":"crypto.decrypt","params":[]},{"name":"crypto.encrypt","params":[]},{"name":"crypto.hash","params":[]},{"name":"crypto.kdf","params":[]},{"name":"crypto.key_exchange","params":[]},{"name":"crypto.mac","params":[]},{"name":"crypto.sign","params":[]},{"name":"crypto.verify","params":[]},{"name":"rng.bytes","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_crypto_kdf.pia","hash":"sha256:2b367bc8ca819dfa459025e8c6fc1e27892f9beb5adc02fc18b29928a44607d4"},{"kind":"function","name":"hkdf","extern":null,"type_signature":"(str, str, str, int) -> result[str, std_crypto_error::CryptoError]","return_type":{"kind":"result","ok":{"kind":"str"},"error":{"kind":"named","name":"std_crypto_error::CryptoError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"salt","type":{"kind":"str"},"has_default":false,"default":null},{"name":"ikm","type":{"kind":"str"},"has_default":false,"default":null},{"name":"info","type":{"kind":"str"},"has_default":false,"default":null},{"name":"length","type":{"kind":"int"},"has_default":false,"default":null}],"required_cap":["crypto"],"caller_required_cap":["crypto"],"module_cap_ceiling":["crypto","rng"],"effects":["crypto"],"caller_required_effect":["crypto"],"effect_module_ceiling":["crypto","fail","rng"],"privileges":[{"name":"crypto.mac","params":[]}],"caller_required_privileges":[{"name":"crypto.mac","params":[]}],"module_privilege_ceiling":[{"name":"crypto.decrypt","params":[]},{"name":"crypto.encrypt","params":[]},{"name":"crypto.hash","params":[]},{"name":"crypto.kdf","params":[]},{"name":"crypto.key_exchange","params":[]},{"name":"crypto.mac","params":[]},{"name":"crypto.sign","params":[]},{"name":"crypto.verify","params":[]},{"name":"rng.bytes","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_crypto_kdf.pia","hash":"sha256:2b367bc8ca819dfa459025e8c6fc1e27892f9beb5adc02fc18b29928a44607d4"},{"kind":"function","name":"pbkdf2_sha256","extern":null,"type_signature":"(str, str, int, int) -> result[str, std_crypto_error::CryptoError]","return_type":{"kind":"result","ok":{"kind":"str"},"error":{"kind":"named","name":"std_crypto_error::CryptoError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"password","type":{"kind":"str"},"has_default":false,"default":null},{"name":"salt","type":{"kind":"str"},"has_default":false,"default":null},{"name":"iterations","type":{"kind":"int"},"has_default":false,"default":null},{"name":"dklen","type":{"kind":"int"},"has_default":false,"default":null}],"required_cap":["crypto"],"caller_required_cap":["crypto"],"module_cap_ceiling":["crypto","rng"],"effects":["crypto"],"caller_required_effect":["crypto"],"effect_module_ceiling":["crypto","fail","rng"],"privileges":[{"name":"crypto.kdf","params":[]}],"caller_required_privileges":[{"name":"crypto.kdf","params":[]}],"module_privilege_ceiling":[{"name":"crypto.decrypt","params":[]},{"name":"crypto.encrypt","params":[]},{"name":"crypto.hash","params":[]},{"name":"crypto.kdf","params":[]},{"name":"crypto.key_exchange","params":[]},{"name":"crypto.mac","params":[]},{"name":"crypto.sign","params":[]},{"name":"crypto.verify","params":[]},{"name":"rng.bytes","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_crypto_kdf.pia","hash":"sha256:2b367bc8ca819dfa459025e8c6fc1e27892f9beb5adc02fc18b29928a44607d4"},{"kind":"function","name":"verify_password","extern":null,"type_signature":"(str, str) -> bool","return_type":{"kind":"bool"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"password","type":{"kind":"str"},"has_default":false,"default":null},{"name":"encoded","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":["crypto"],"caller_required_cap":["crypto"],"module_cap_ceiling":["crypto","rng"],"effects":["crypto","fail"],"caller_required_effect":["crypto","fail"],"effect_module_ceiling":["crypto","fail","rng"],"privileges":[{"name":"crypto.kdf","params":[]}],"caller_required_privileges":[{"name":"crypto.kdf","params":[]}],"module_privilege_ceiling":[{"name":"crypto.decrypt","params":[]},{"name":"crypto.encrypt","params":[]},{"name":"crypto.hash","params":[]},{"name":"crypto.kdf","params":[]},{"name":"crypto.key_exchange","params":[]},{"name":"crypto.mac","params":[]},{"name":"crypto.sign","params":[]},{"name":"crypto.verify","params":[]},{"name":"rng.bytes","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_crypto_kdf.pia","hash":"sha256:2b367bc8ca819dfa459025e8c6fc1e27892f9beb5adc02fc18b29928a44607d4"}],"dependencies":["std_crypto_error::CryptoError"],"expose_list":["pbkdf2_sha256","derive_key","hkdf","argon2id","hash_password","verify_password"],"confirm":[]}
```
