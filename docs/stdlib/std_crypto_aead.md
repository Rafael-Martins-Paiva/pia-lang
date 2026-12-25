# std_crypto_aead

Checked Pia contract for `stdlib/std_crypto_aead.pia`.

## aead_decrypt_final

```pia
(std_crypto_aead::AeadStream, str) -> result[unit, std_crypto_error::CryptoError]
```

Finish decryption, verifying the 16-byte tag (Err(AuthenticationFailed) on mismatch).

## aead_decrypt_new

```pia
(str, str, str) -> result[std_crypto_aead::AeadStream, std_crypto_error::CryptoError]
```

Start a streaming AEAD decryption (key 32 bytes, nonce 12 bytes).

## aead_encrypt_final

```pia
(std_crypto_aead::AeadStream) -> result[str, std_crypto_error::CryptoError]
```

Finish encryption, returning the Poly1305 tag.

## aead_encrypt_new

```pia
(str, str, str) -> result[std_crypto_aead::AeadStream, std_crypto_error::CryptoError]
```

Start a streaming AEAD encryption (key 32 bytes, nonce 12 bytes).

## aead_update

```pia
(std_crypto_aead::AeadStream, str) -> result[str, std_crypto_error::CryptoError]
```

Process one chunk; decrypt streams release plaintext before tag verification at final.

## decrypt

```pia
(str, str, str) -> result[str, std_crypto_error::CryptoError]
```

Reverse encrypt; Err(AuthenticationFailed) on tag mismatch, Err(CiphertextTooShort) under 28 bytes.

## decrypt_with_nonce

```pia
(str, str, str, str) -> result[str, std_crypto_error::CryptoError]
```

AEAD decrypt with a caller nonce; tag mismatch is Err(AuthenticationFailed).

## encrypt

```pia
(str, str, str) -> result[str, std_crypto_error::CryptoError]
```

ChaCha20-Poly1305 AEAD with a fresh random nonce prepended to the ciphertext.

## encrypt_with_nonce

```pia
(str, str, str, str) -> result[str, std_crypto_error::CryptoError]
```

AEAD with a caller nonce (12 bytes); prefer encrypt unless determinism is required.

## AeadStream

```pia
AeadStream
```

Opaque streaming AEAD context (encrypt or decrypt direction fixed at creation).

## Contract

```json
{"schema_version":"0.1","module":{"name":"std_crypto_aead","version":"0.1.0","origin":"stdlib/std_crypto_aead.pia","package":null,"hash":"sha256:f3d484738c935f2c8ee389d1567105363c94cfd63bfef59ad3f090c1ec73405d","provenance_signature":null,"trust_root":null,"allowlist":[],"policy":{"no_expose_all":false,"no_expose_all_in_release":false,"require_trusted_imports":false,"no_ambient_capabilities":false,"no_dynamic_eval":false,"extra":[]}},"module_cap_ceiling":["crypto","rng"],"module_effects":["crypto","fail","rng"],"module_privileges":[{"name":"crypto.decrypt","params":[]},{"name":"crypto.encrypt","params":[]},{"name":"crypto.hash","params":[]},{"name":"crypto.kdf","params":[]},{"name":"crypto.key_exchange","params":[]},{"name":"crypto.mac","params":[]},{"name":"crypto.sign","params":[]},{"name":"crypto.verify","params":[]},{"name":"rng.bytes","params":[]}],"trust":[],"exposed_items":[{"kind":"function","name":"aead_decrypt_final","extern":null,"type_signature":"(std_crypto_aead::AeadStream, str) -> result[unit, std_crypto_error::CryptoError]","return_type":{"kind":"result","ok":{"kind":"unit"},"error":{"kind":"named","name":"std_crypto_error::CryptoError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"stream","type":{"kind":"named","name":"std_crypto_aead::AeadStream","args":[]},"has_default":false,"default":null},{"name":"tag","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":["crypto"],"caller_required_cap":["crypto"],"module_cap_ceiling":["crypto","rng"],"effects":["crypto"],"caller_required_effect":["crypto"],"effect_module_ceiling":["crypto","fail","rng"],"privileges":[{"name":"crypto.decrypt","params":[]}],"caller_required_privileges":[{"name":"crypto.decrypt","params":[]}],"module_privilege_ceiling":[{"name":"crypto.decrypt","params":[]},{"name":"crypto.encrypt","params":[]},{"name":"crypto.hash","params":[]},{"name":"crypto.kdf","params":[]},{"name":"crypto.key_exchange","params":[]},{"name":"crypto.mac","params":[]},{"name":"crypto.sign","params":[]},{"name":"crypto.verify","params":[]},{"name":"rng.bytes","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_crypto_aead.pia","hash":"sha256:f3d484738c935f2c8ee389d1567105363c94cfd63bfef59ad3f090c1ec73405d"},{"kind":"function","name":"aead_decrypt_new","extern":null,"type_signature":"(str, str, str) -> result[std_crypto_aead::AeadStream, std_crypto_error::CryptoError]","return_type":{"kind":"result","ok":{"kind":"named","name":"std_crypto_aead::AeadStream","args":[]},"error":{"kind":"named","name":"std_crypto_error::CryptoError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"key","type":{"kind":"str"},"has_default":false,"default":null},{"name":"nonce","type":{"kind":"str"},"has_default":false,"default":null},{"name":"aad","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":["crypto"],"caller_required_cap":["crypto"],"module_cap_ceiling":["crypto","rng"],"effects":["crypto"],"caller_required_effect":["crypto"],"effect_module_ceiling":["crypto","fail","rng"],"privileges":[{"name":"crypto.decrypt","params":[]}],"caller_required_privileges":[{"name":"crypto.decrypt","params":[]}],"module_privilege_ceiling":[{"name":"crypto.decrypt","params":[]},{"name":"crypto.encrypt","params":[]},{"name":"crypto.hash","params":[]},{"name":"crypto.kdf","params":[]},{"name":"crypto.key_exchange","params":[]},{"name":"crypto.mac","params":[]},{"name":"crypto.sign","params":[]},{"name":"crypto.verify","params":[]},{"name":"rng.bytes","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_crypto_aead.pia","hash":"sha256:f3d484738c935f2c8ee389d1567105363c94cfd63bfef59ad3f090c1ec73405d"},{"kind":"function","name":"aead_encrypt_final","extern":null,"type_signature":"(std_crypto_aead::AeadStream) -> result[str, std_crypto_error::CryptoError]","return_type":{"kind":"result","ok":{"kind":"str"},"error":{"kind":"named","name":"std_crypto_error::CryptoError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"stream","type":{"kind":"named","name":"std_crypto_aead::AeadStream","args":[]},"has_default":false,"default":null}],"required_cap":["crypto"],"caller_required_cap":["crypto"],"module_cap_ceiling":["crypto","rng"],"effects":["crypto"],"caller_required_effect":["crypto"],"effect_module_ceiling":["crypto","fail","rng"],"privileges":[{"name":"crypto.encrypt","params":[]}],"caller_required_privileges":[{"name":"crypto.encrypt","params":[]}],"module_privilege_ceiling":[{"name":"crypto.decrypt","params":[]},{"name":"crypto.encrypt","params":[]},{"name":"crypto.hash","params":[]},{"name":"crypto.kdf","params":[]},{"name":"crypto.key_exchange","params":[]},{"name":"crypto.mac","params":[]},{"name":"crypto.sign","params":[]},{"name":"crypto.verify","params":[]},{"name":"rng.bytes","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_crypto_aead.pia","hash":"sha256:f3d484738c935f2c8ee389d1567105363c94cfd63bfef59ad3f090c1ec73405d"},{"kind":"function","name":"aead_encrypt_new","extern":null,"type_signature":"(str, str, str) -> result[std_crypto_aead::AeadStream, std_crypto_error::CryptoError]","return_type":{"kind":"result","ok":{"kind":"named","name":"std_crypto_aead::AeadStream","args":[]},"error":{"kind":"named","name":"std_crypto_error::CryptoError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"key","type":{"kind":"str"},"has_default":false,"default":null},{"name":"nonce","type":{"kind":"str"},"has_default":false,"default":null},{"name":"aad","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":["crypto"],"caller_required_cap":["crypto"],"module_cap_ceiling":["crypto","rng"],"effects":["crypto"],"caller_required_effect":["crypto"],"effect_module_ceiling":["crypto","fail","rng"],"privileges":[{"name":"crypto.encrypt","params":[]}],"caller_required_privileges":[{"name":"crypto.encrypt","params":[]}],"module_privilege_ceiling":[{"name":"crypto.decrypt","params":[]},{"name":"crypto.encrypt","params":[]},{"name":"crypto.hash","params":[]},{"name":"crypto.kdf","params":[]},{"name":"crypto.key_exchange","params":[]},{"name":"crypto.mac","params":[]},{"name":"crypto.sign","params":[]},{"name":"crypto.verify","params":[]},{"name":"rng.bytes","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_crypto_aead.pia","hash":"sha256:f3d484738c935f2c8ee389d1567105363c94cfd63bfef59ad3f090c1ec73405d"},{"kind":"function","name":"aead_update","extern":null,"type_signature":"(std_crypto_aead::AeadStream, str) -> result[str, std_crypto_error::CryptoError]","return_type":{"kind":"result","ok":{"kind":"str"},"error":{"kind":"named","name":"std_crypto_error::CryptoError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"stream","type":{"kind":"named","name":"std_crypto_aead::AeadStream","args":[]},"has_default":false,"default":null},{"name":"chunk","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":["crypto"],"caller_required_cap":["crypto"],"module_cap_ceiling":["crypto","rng"],"effects":["crypto"],"caller_required_effect":["crypto"],"effect_module_ceiling":["crypto","fail","rng"],"privileges":[{"name":"crypto.decrypt","params":[]},{"name":"crypto.encrypt","params":[]}],"caller_required_privileges":[{"name":"crypto.decrypt","params":[]},{"name":"crypto.encrypt","params":[]}],"module_privilege_ceiling":[{"name":"crypto.decrypt","params":[]},{"name":"crypto.encrypt","params":[]},{"name":"crypto.hash","params":[]},{"name":"crypto.kdf","params":[]},{"name":"crypto.key_exchange","params":[]},{"name":"crypto.mac","params":[]},{"name":"crypto.sign","params":[]},{"name":"crypto.verify","params":[]},{"name":"rng.bytes","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_crypto_aead.pia","hash":"sha256:f3d484738c935f2c8ee389d1567105363c94cfd63bfef59ad3f090c1ec73405d"},{"kind":"function","name":"decrypt","extern":null,"type_signature":"(str, str, str) -> result[str, std_crypto_error::CryptoError]","return_type":{"kind":"result","ok":{"kind":"str"},"error":{"kind":"named","name":"std_crypto_error::CryptoError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"key","type":{"kind":"str"},"has_default":false,"default":null},{"name":"data","type":{"kind":"str"},"has_default":false,"default":null},{"name":"aad","type":{"kind":"str"},"has_default":true,"default":{"kind":"str","value":""}}],"required_cap":["crypto"],"caller_required_cap":["crypto"],"module_cap_ceiling":["crypto","rng"],"effects":["crypto"],"caller_required_effect":["crypto"],"effect_module_ceiling":["crypto","fail","rng"],"privileges":[{"name":"crypto.decrypt","params":[]}],"caller_required_privileges":[{"name":"crypto.decrypt","params":[]}],"module_privilege_ceiling":[{"name":"crypto.decrypt","params":[]},{"name":"crypto.encrypt","params":[]},{"name":"crypto.hash","params":[]},{"name":"crypto.kdf","params":[]},{"name":"crypto.key_exchange","params":[]},{"name":"crypto.mac","params":[]},{"name":"crypto.sign","params":[]},{"name":"crypto.verify","params":[]},{"name":"rng.bytes","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_crypto_aead.pia","hash":"sha256:f3d484738c935f2c8ee389d1567105363c94cfd63bfef59ad3f090c1ec73405d"},{"kind":"function","name":"decrypt_with_nonce","extern":null,"type_signature":"(str, str, str, str) -> result[str, std_crypto_error::CryptoError]","return_type":{"kind":"result","ok":{"kind":"str"},"error":{"kind":"named","name":"std_crypto_error::CryptoError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"key","type":{"kind":"str"},"has_default":false,"default":null},{"name":"nonce","type":{"kind":"str"},"has_default":false,"default":null},{"name":"ciphertext","type":{"kind":"str"},"has_default":false,"default":null},{"name":"aad","type":{"kind":"str"},"has_default":true,"default":{"kind":"str","value":""}}],"required_cap":["crypto"],"caller_required_cap":["crypto"],"module_cap_ceiling":["crypto","rng"],"effects":["crypto"],"caller_required_effect":["crypto"],"effect_module_ceiling":["crypto","fail","rng"],"privileges":[{"name":"crypto.decrypt","params":[]}],"caller_required_privileges":[{"name":"crypto.decrypt","params":[]}],"module_privilege_ceiling":[{"name":"crypto.decrypt","params":[]},{"name":"crypto.encrypt","params":[]},{"name":"crypto.hash","params":[]},{"name":"crypto.kdf","params":[]},{"name":"crypto.key_exchange","params":[]},{"name":"crypto.mac","params":[]},{"name":"crypto.sign","params":[]},{"name":"crypto.verify","params":[]},{"name":"rng.bytes","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_crypto_aead.pia","hash":"sha256:f3d484738c935f2c8ee389d1567105363c94cfd63bfef59ad3f090c1ec73405d"},{"kind":"function","name":"encrypt","extern":null,"type_signature":"(str, str, str) -> result[str, std_crypto_error::CryptoError]","return_type":{"kind":"result","ok":{"kind":"str"},"error":{"kind":"named","name":"std_crypto_error::CryptoError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"key","type":{"kind":"str"},"has_default":false,"default":null},{"name":"plaintext","type":{"kind":"str"},"has_default":false,"default":null},{"name":"aad","type":{"kind":"str"},"has_default":true,"default":{"kind":"str","value":""}}],"required_cap":["crypto","rng"],"caller_required_cap":["crypto","rng"],"module_cap_ceiling":["crypto","rng"],"effects":["crypto","rng"],"caller_required_effect":["crypto","rng"],"effect_module_ceiling":["crypto","fail","rng"],"privileges":[{"name":"crypto.encrypt","params":[]},{"name":"rng.bytes","params":[]}],"caller_required_privileges":[{"name":"crypto.encrypt","params":[]},{"name":"rng.bytes","params":[]}],"module_privilege_ceiling":[{"name":"crypto.decrypt","params":[]},{"name":"crypto.encrypt","params":[]},{"name":"crypto.hash","params":[]},{"name":"crypto.kdf","params":[]},{"name":"crypto.key_exchange","params":[]},{"name":"crypto.mac","params":[]},{"name":"crypto.sign","params":[]},{"name":"crypto.verify","params":[]},{"name":"rng.bytes","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_crypto_aead.pia","hash":"sha256:f3d484738c935f2c8ee389d1567105363c94cfd63bfef59ad3f090c1ec73405d"},{"kind":"function","name":"encrypt_with_nonce","extern":null,"type_signature":"(str, str, str, str) -> result[str, std_crypto_error::CryptoError]","return_type":{"kind":"result","ok":{"kind":"str"},"error":{"kind":"named","name":"std_crypto_error::CryptoError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"key","type":{"kind":"str"},"has_default":false,"default":null},{"name":"nonce","type":{"kind":"str"},"has_default":false,"default":null},{"name":"plaintext","type":{"kind":"str"},"has_default":false,"default":null},{"name":"aad","type":{"kind":"str"},"has_default":true,"default":{"kind":"str","value":""}}],"required_cap":["crypto"],"caller_required_cap":["crypto"],"module_cap_ceiling":["crypto","rng"],"effects":["crypto"],"caller_required_effect":["crypto"],"effect_module_ceiling":["crypto","fail","rng"],"privileges":[{"name":"crypto.encrypt","params":[]}],"caller_required_privileges":[{"name":"crypto.encrypt","params":[]}],"module_privilege_ceiling":[{"name":"crypto.decrypt","params":[]},{"name":"crypto.encrypt","params":[]},{"name":"crypto.hash","params":[]},{"name":"crypto.kdf","params":[]},{"name":"crypto.key_exchange","params":[]},{"name":"crypto.mac","params":[]},{"name":"crypto.sign","params":[]},{"name":"crypto.verify","params":[]},{"name":"rng.bytes","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_crypto_aead.pia","hash":"sha256:f3d484738c935f2c8ee389d1567105363c94cfd63bfef59ad3f090c1ec73405d"},{"kind":"opaque","name":"AeadStream","type_signature":"AeadStream","type_params":[],"type_param_constraints":[],"linear":false,"derive":[],"fields":[],"constructors":[],"origin":"stdlib/std_crypto_aead.pia","hash":"sha256:f3d484738c935f2c8ee389d1567105363c94cfd63bfef59ad3f090c1ec73405d"}],"dependencies":["std_crypto_aead::AeadStream","std_crypto_error::CryptoError"],"expose_list":["AeadStream","aead_encrypt_new","aead_decrypt_new","aead_update","aead_encrypt_final","aead_decrypt_final","encrypt_with_nonce","decrypt_with_nonce","encrypt","decrypt"],"confirm":[]}
```
