# std_crypto_random

Checked Pia contract for `stdlib/std_crypto_random.pia`.

## new_key

```pia
() -> result[str, std_crypto_error::CryptoError]
```

A fresh 32-byte random key.

## random_bytes

```pia
(int) -> result[str, std_crypto_error::CryptoError]
```

count OS-random bytes; Err(RandomUnavailable) when no OS source exists.

## secure_eq

```pia
(str, str) -> bool
```

Constant-time string equality (pure, no privileges).

## wipe_bytes

```pia
(bytes) -> unit
```

Best-effort in-place zeroization of a bytes buffer (aliases observe it; copies do not).

## wipe_text

```pia
(str) -> unit
```

Best-effort zeroization of a buffer in place: aliases sharing
the same str/bytes value observe the wipe; copies made before
the call are unaffected. Variables holding computed secrets
(call results) are wiped in place; literal lets may be
substituted by the compiler at the use site, in which case the
wipe applies to that temporary.
Best-effort in-place zeroization of a str buffer (aliases observe it; copies do not).

## Contract

```json
{"schema_version":"0.1","module":{"name":"std_crypto_random","version":"0.1.0","origin":"stdlib/std_crypto_random.pia","package":null,"hash":"sha256:4bbf9abb07a2abf1d83dad9c7362dda4deb1264bd2c7bfc31b8e741bd0bf3083","provenance_signature":null,"trust_root":null,"allowlist":[],"policy":{"no_expose_all":false,"no_expose_all_in_release":false,"require_trusted_imports":false,"no_ambient_capabilities":false,"no_dynamic_eval":false,"extra":[]}},"module_cap_ceiling":["crypto","rng"],"module_effects":["crypto","fail","rng"],"module_privileges":[{"name":"crypto.decrypt","params":[]},{"name":"crypto.encrypt","params":[]},{"name":"crypto.hash","params":[]},{"name":"crypto.kdf","params":[]},{"name":"crypto.key_exchange","params":[]},{"name":"crypto.mac","params":[]},{"name":"crypto.sign","params":[]},{"name":"crypto.verify","params":[]},{"name":"rng.bytes","params":[]}],"trust":[],"exposed_items":[{"kind":"function","name":"new_key","extern":null,"type_signature":"() -> result[str, std_crypto_error::CryptoError]","return_type":{"kind":"result","ok":{"kind":"str"},"error":{"kind":"named","name":"std_crypto_error::CryptoError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[],"required_cap":["rng"],"caller_required_cap":["rng"],"module_cap_ceiling":["crypto","rng"],"effects":["rng"],"caller_required_effect":["rng"],"effect_module_ceiling":["crypto","fail","rng"],"privileges":[{"name":"rng.bytes","params":[]}],"caller_required_privileges":[{"name":"rng.bytes","params":[]}],"module_privilege_ceiling":[{"name":"crypto.decrypt","params":[]},{"name":"crypto.encrypt","params":[]},{"name":"crypto.hash","params":[]},{"name":"crypto.kdf","params":[]},{"name":"crypto.key_exchange","params":[]},{"name":"crypto.mac","params":[]},{"name":"crypto.sign","params":[]},{"name":"crypto.verify","params":[]},{"name":"rng.bytes","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_crypto_random.pia","hash":"sha256:4bbf9abb07a2abf1d83dad9c7362dda4deb1264bd2c7bfc31b8e741bd0bf3083"},{"kind":"function","name":"random_bytes","extern":null,"type_signature":"(int) -> result[str, std_crypto_error::CryptoError]","return_type":{"kind":"result","ok":{"kind":"str"},"error":{"kind":"named","name":"std_crypto_error::CryptoError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"count","type":{"kind":"int"},"has_default":false,"default":null}],"required_cap":["rng"],"caller_required_cap":["rng"],"module_cap_ceiling":["crypto","rng"],"effects":["rng"],"caller_required_effect":["rng"],"effect_module_ceiling":["crypto","fail","rng"],"privileges":[{"name":"rng.bytes","params":[]}],"caller_required_privileges":[{"name":"rng.bytes","params":[]}],"module_privilege_ceiling":[{"name":"crypto.decrypt","params":[]},{"name":"crypto.encrypt","params":[]},{"name":"crypto.hash","params":[]},{"name":"crypto.kdf","params":[]},{"name":"crypto.key_exchange","params":[]},{"name":"crypto.mac","params":[]},{"name":"crypto.sign","params":[]},{"name":"crypto.verify","params":[]},{"name":"rng.bytes","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_crypto_random.pia","hash":"sha256:4bbf9abb07a2abf1d83dad9c7362dda4deb1264bd2c7bfc31b8e741bd0bf3083"},{"kind":"function","name":"secure_eq","extern":null,"type_signature":"(str, str) -> bool","return_type":{"kind":"bool"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"left","type":{"kind":"str"},"has_default":false,"default":null},{"name":"right","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":["crypto","rng"],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["crypto","fail","rng"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[{"name":"crypto.decrypt","params":[]},{"name":"crypto.encrypt","params":[]},{"name":"crypto.hash","params":[]},{"name":"crypto.kdf","params":[]},{"name":"crypto.key_exchange","params":[]},{"name":"crypto.mac","params":[]},{"name":"crypto.sign","params":[]},{"name":"crypto.verify","params":[]},{"name":"rng.bytes","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_crypto_random.pia","hash":"sha256:4bbf9abb07a2abf1d83dad9c7362dda4deb1264bd2c7bfc31b8e741bd0bf3083"},{"kind":"function","name":"wipe_bytes","extern":null,"type_signature":"(bytes) -> unit","return_type":{"kind":"unit"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"bytes"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":["crypto","rng"],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["crypto","fail","rng"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[{"name":"crypto.decrypt","params":[]},{"name":"crypto.encrypt","params":[]},{"name":"crypto.hash","params":[]},{"name":"crypto.kdf","params":[]},{"name":"crypto.key_exchange","params":[]},{"name":"crypto.mac","params":[]},{"name":"crypto.sign","params":[]},{"name":"crypto.verify","params":[]},{"name":"rng.bytes","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_crypto_random.pia","hash":"sha256:4bbf9abb07a2abf1d83dad9c7362dda4deb1264bd2c7bfc31b8e741bd0bf3083"},{"kind":"function","name":"wipe_text","extern":null,"type_signature":"(str) -> unit","return_type":{"kind":"unit"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":["crypto","rng"],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["crypto","fail","rng"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[{"name":"crypto.decrypt","params":[]},{"name":"crypto.encrypt","params":[]},{"name":"crypto.hash","params":[]},{"name":"crypto.kdf","params":[]},{"name":"crypto.key_exchange","params":[]},{"name":"crypto.mac","params":[]},{"name":"crypto.sign","params":[]},{"name":"crypto.verify","params":[]},{"name":"rng.bytes","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_crypto_random.pia","hash":"sha256:4bbf9abb07a2abf1d83dad9c7362dda4deb1264bd2c7bfc31b8e741bd0bf3083"}],"dependencies":["std_crypto_error::CryptoError"],"expose_list":["random_bytes","new_key","secure_eq","wipe_text","wipe_bytes"],"confirm":[]}
```
