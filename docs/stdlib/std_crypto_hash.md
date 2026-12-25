# std_crypto_hash

Checked Pia contract for `stdlib/std_crypto_hash.pia`.

## hmac_sha256

```pia
(str, str) -> str
```

HMAC-SHA256 raw digest.

## sha256

```pia
(str) -> str
```

SHA-256 digest (raw bytes as str).

## sha256_final

```pia
(std_crypto_hash::Sha256Ctx) -> result[str, std_crypto_error::CryptoError]
```

Finish a SHA-256 context, returning the raw digest.

## sha256_hex

```pia
(str) -> str
```

SHA-256 digest as lowercase hex.

## sha256_new

```pia
() -> result[std_crypto_hash::Sha256Ctx, std_crypto_error::CryptoError]
```

Start an incremental SHA-256 context.

## sha256_update

```pia
(std_crypto_hash::Sha256Ctx, str) -> result[unit, std_crypto_error::CryptoError]
```

Feed data into a SHA-256 context.

## Sha256Ctx

```pia
Sha256Ctx
```

Opaque handles: values come only from the gated primitives
below (re-typed in the checker, ADR 0007 section 4); user code
cannot forge a context or stream.
Opaque incremental SHA-256 context from sha256_new.

## Contract

```json
{"schema_version":"0.1","module":{"name":"std_crypto_hash","version":"0.1.0","origin":"stdlib/std_crypto_hash.pia","package":null,"hash":"sha256:f3691eeb98352b15e6aaa98cbb57ee8dc0f8c2c109a3eca9890aa47fb7ae8e82","provenance_signature":null,"trust_root":null,"allowlist":[],"policy":{"no_expose_all":false,"no_expose_all_in_release":false,"require_trusted_imports":false,"no_ambient_capabilities":false,"no_dynamic_eval":false,"extra":[]}},"module_cap_ceiling":["crypto","rng"],"module_effects":["crypto","fail","rng"],"module_privileges":[{"name":"crypto.decrypt","params":[]},{"name":"crypto.encrypt","params":[]},{"name":"crypto.hash","params":[]},{"name":"crypto.kdf","params":[]},{"name":"crypto.key_exchange","params":[]},{"name":"crypto.mac","params":[]},{"name":"crypto.sign","params":[]},{"name":"crypto.verify","params":[]},{"name":"rng.bytes","params":[]}],"trust":[],"exposed_items":[{"kind":"function","name":"hmac_sha256","extern":null,"type_signature":"(str, str) -> str","return_type":{"kind":"str"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"key","type":{"kind":"str"},"has_default":false,"default":null},{"name":"data","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":["crypto"],"caller_required_cap":["crypto"],"module_cap_ceiling":["crypto","rng"],"effects":["crypto"],"caller_required_effect":["crypto"],"effect_module_ceiling":["crypto","fail","rng"],"privileges":[{"name":"crypto.mac","params":[]}],"caller_required_privileges":[{"name":"crypto.mac","params":[]}],"module_privilege_ceiling":[{"name":"crypto.decrypt","params":[]},{"name":"crypto.encrypt","params":[]},{"name":"crypto.hash","params":[]},{"name":"crypto.kdf","params":[]},{"name":"crypto.key_exchange","params":[]},{"name":"crypto.mac","params":[]},{"name":"crypto.sign","params":[]},{"name":"crypto.verify","params":[]},{"name":"rng.bytes","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_crypto_hash.pia","hash":"sha256:f3691eeb98352b15e6aaa98cbb57ee8dc0f8c2c109a3eca9890aa47fb7ae8e82"},{"kind":"function","name":"sha256","extern":null,"type_signature":"(str) -> str","return_type":{"kind":"str"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"data","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":["crypto"],"caller_required_cap":["crypto"],"module_cap_ceiling":["crypto","rng"],"effects":["crypto"],"caller_required_effect":["crypto"],"effect_module_ceiling":["crypto","fail","rng"],"privileges":[{"name":"crypto.hash","params":[]}],"caller_required_privileges":[{"name":"crypto.hash","params":[]}],"module_privilege_ceiling":[{"name":"crypto.decrypt","params":[]},{"name":"crypto.encrypt","params":[]},{"name":"crypto.hash","params":[]},{"name":"crypto.kdf","params":[]},{"name":"crypto.key_exchange","params":[]},{"name":"crypto.mac","params":[]},{"name":"crypto.sign","params":[]},{"name":"crypto.verify","params":[]},{"name":"rng.bytes","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_crypto_hash.pia","hash":"sha256:f3691eeb98352b15e6aaa98cbb57ee8dc0f8c2c109a3eca9890aa47fb7ae8e82"},{"kind":"function","name":"sha256_final","extern":null,"type_signature":"(std_crypto_hash::Sha256Ctx) -> result[str, std_crypto_error::CryptoError]","return_type":{"kind":"result","ok":{"kind":"str"},"error":{"kind":"named","name":"std_crypto_error::CryptoError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"ctx","type":{"kind":"named","name":"std_crypto_hash::Sha256Ctx","args":[]},"has_default":false,"default":null}],"required_cap":["crypto"],"caller_required_cap":["crypto"],"module_cap_ceiling":["crypto","rng"],"effects":["crypto"],"caller_required_effect":["crypto"],"effect_module_ceiling":["crypto","fail","rng"],"privileges":[{"name":"crypto.hash","params":[]}],"caller_required_privileges":[{"name":"crypto.hash","params":[]}],"module_privilege_ceiling":[{"name":"crypto.decrypt","params":[]},{"name":"crypto.encrypt","params":[]},{"name":"crypto.hash","params":[]},{"name":"crypto.kdf","params":[]},{"name":"crypto.key_exchange","params":[]},{"name":"crypto.mac","params":[]},{"name":"crypto.sign","params":[]},{"name":"crypto.verify","params":[]},{"name":"rng.bytes","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_crypto_hash.pia","hash":"sha256:f3691eeb98352b15e6aaa98cbb57ee8dc0f8c2c109a3eca9890aa47fb7ae8e82"},{"kind":"function","name":"sha256_hex","extern":null,"type_signature":"(str) -> str","return_type":{"kind":"str"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"data","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":["crypto"],"caller_required_cap":["crypto"],"module_cap_ceiling":["crypto","rng"],"effects":["crypto"],"caller_required_effect":["crypto"],"effect_module_ceiling":["crypto","fail","rng"],"privileges":[{"name":"crypto.hash","params":[]}],"caller_required_privileges":[{"name":"crypto.hash","params":[]}],"module_privilege_ceiling":[{"name":"crypto.decrypt","params":[]},{"name":"crypto.encrypt","params":[]},{"name":"crypto.hash","params":[]},{"name":"crypto.kdf","params":[]},{"name":"crypto.key_exchange","params":[]},{"name":"crypto.mac","params":[]},{"name":"crypto.sign","params":[]},{"name":"crypto.verify","params":[]},{"name":"rng.bytes","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_crypto_hash.pia","hash":"sha256:f3691eeb98352b15e6aaa98cbb57ee8dc0f8c2c109a3eca9890aa47fb7ae8e82"},{"kind":"function","name":"sha256_new","extern":null,"type_signature":"() -> result[std_crypto_hash::Sha256Ctx, std_crypto_error::CryptoError]","return_type":{"kind":"result","ok":{"kind":"named","name":"std_crypto_hash::Sha256Ctx","args":[]},"error":{"kind":"named","name":"std_crypto_error::CryptoError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[],"required_cap":["crypto"],"caller_required_cap":["crypto"],"module_cap_ceiling":["crypto","rng"],"effects":["crypto"],"caller_required_effect":["crypto"],"effect_module_ceiling":["crypto","fail","rng"],"privileges":[{"name":"crypto.hash","params":[]}],"caller_required_privileges":[{"name":"crypto.hash","params":[]}],"module_privilege_ceiling":[{"name":"crypto.decrypt","params":[]},{"name":"crypto.encrypt","params":[]},{"name":"crypto.hash","params":[]},{"name":"crypto.kdf","params":[]},{"name":"crypto.key_exchange","params":[]},{"name":"crypto.mac","params":[]},{"name":"crypto.sign","params":[]},{"name":"crypto.verify","params":[]},{"name":"rng.bytes","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_crypto_hash.pia","hash":"sha256:f3691eeb98352b15e6aaa98cbb57ee8dc0f8c2c109a3eca9890aa47fb7ae8e82"},{"kind":"function","name":"sha256_update","extern":null,"type_signature":"(std_crypto_hash::Sha256Ctx, str) -> result[unit, std_crypto_error::CryptoError]","return_type":{"kind":"result","ok":{"kind":"unit"},"error":{"kind":"named","name":"std_crypto_error::CryptoError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"ctx","type":{"kind":"named","name":"std_crypto_hash::Sha256Ctx","args":[]},"has_default":false,"default":null},{"name":"data","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":["crypto"],"caller_required_cap":["crypto"],"module_cap_ceiling":["crypto","rng"],"effects":["crypto"],"caller_required_effect":["crypto"],"effect_module_ceiling":["crypto","fail","rng"],"privileges":[{"name":"crypto.hash","params":[]}],"caller_required_privileges":[{"name":"crypto.hash","params":[]}],"module_privilege_ceiling":[{"name":"crypto.decrypt","params":[]},{"name":"crypto.encrypt","params":[]},{"name":"crypto.hash","params":[]},{"name":"crypto.kdf","params":[]},{"name":"crypto.key_exchange","params":[]},{"name":"crypto.mac","params":[]},{"name":"crypto.sign","params":[]},{"name":"crypto.verify","params":[]},{"name":"rng.bytes","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_crypto_hash.pia","hash":"sha256:f3691eeb98352b15e6aaa98cbb57ee8dc0f8c2c109a3eca9890aa47fb7ae8e82"},{"kind":"opaque","name":"Sha256Ctx","type_signature":"Sha256Ctx","type_params":[],"type_param_constraints":[],"linear":false,"derive":[],"fields":[],"constructors":[],"origin":"stdlib/std_crypto_hash.pia","hash":"sha256:f3691eeb98352b15e6aaa98cbb57ee8dc0f8c2c109a3eca9890aa47fb7ae8e82"}],"dependencies":["std_crypto_error::CryptoError","std_crypto_hash::Sha256Ctx"],"expose_list":["Sha256Ctx","sha256","sha256_hex","hmac_sha256","sha256_new","sha256_update","sha256_final"],"confirm":[]}
```
