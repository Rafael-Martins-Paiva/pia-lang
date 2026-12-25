# std_crypto_asym

Checked Pia contract for `stdlib/std_crypto_asym.pia`.

## ed25519_new_keypair

```pia
() -> result[(str, str), std_crypto_error::CryptoError]
```

Fresh (secret, public) Ed25519 keypair from OS randomness.

## ed25519_public

```pia
(str) -> result[str, std_crypto_error::CryptoError]
```

Derive the Ed25519 public key from a 32-byte secret.

## ed25519_sign

```pia
(str, str) -> result[str, std_crypto_error::CryptoError]
```

Sign a message with a 32-byte Ed25519 secret.

## ed25519_verify

```pia
(str, str, str) -> bool
```

Verify an Ed25519 signature; false on any failure.

## x25519_public

```pia
(str) -> result[str, std_crypto_error::CryptoError]
```

Derive the X25519 public key from a 32-byte secret.

## x25519_shared

```pia
(str, str) -> result[str, std_crypto_error::CryptoError]
```

X25519 shared secret with a peer public key.

## Contract

```json
{"schema_version":"0.1","module":{"name":"std_crypto_asym","version":"0.1.0","origin":"stdlib/std_crypto_asym.pia","package":null,"hash":"sha256:ecd2e66393086aa5bc256d744884090943f2cccdb248e89f89acb4101c53fe2b","provenance_signature":null,"trust_root":null,"allowlist":[],"policy":{"no_expose_all":false,"no_expose_all_in_release":false,"require_trusted_imports":false,"no_ambient_capabilities":false,"no_dynamic_eval":false,"extra":[]}},"module_cap_ceiling":["crypto","rng"],"module_effects":["crypto","fail","rng"],"module_privileges":[{"name":"crypto.decrypt","params":[]},{"name":"crypto.encrypt","params":[]},{"name":"crypto.hash","params":[]},{"name":"crypto.kdf","params":[]},{"name":"crypto.key_exchange","params":[]},{"name":"crypto.mac","params":[]},{"name":"crypto.sign","params":[]},{"name":"crypto.verify","params":[]},{"name":"rng.bytes","params":[]}],"trust":[],"exposed_items":[{"kind":"function","name":"ed25519_new_keypair","extern":null,"type_signature":"() -> result[(str, str), std_crypto_error::CryptoError]","return_type":{"kind":"result","ok":{"kind":"tuple","items":[{"kind":"str"},{"kind":"str"}]},"error":{"kind":"named","name":"std_crypto_error::CryptoError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[],"required_cap":["crypto","rng"],"caller_required_cap":["crypto","rng"],"module_cap_ceiling":["crypto","rng"],"effects":["crypto","rng"],"caller_required_effect":["crypto","rng"],"effect_module_ceiling":["crypto","fail","rng"],"privileges":[{"name":"crypto.sign","params":[]},{"name":"rng.bytes","params":[]}],"caller_required_privileges":[{"name":"crypto.sign","params":[]},{"name":"rng.bytes","params":[]}],"module_privilege_ceiling":[{"name":"crypto.decrypt","params":[]},{"name":"crypto.encrypt","params":[]},{"name":"crypto.hash","params":[]},{"name":"crypto.kdf","params":[]},{"name":"crypto.key_exchange","params":[]},{"name":"crypto.mac","params":[]},{"name":"crypto.sign","params":[]},{"name":"crypto.verify","params":[]},{"name":"rng.bytes","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_crypto_asym.pia","hash":"sha256:ecd2e66393086aa5bc256d744884090943f2cccdb248e89f89acb4101c53fe2b"},{"kind":"function","name":"ed25519_public","extern":null,"type_signature":"(str) -> result[str, std_crypto_error::CryptoError]","return_type":{"kind":"result","ok":{"kind":"str"},"error":{"kind":"named","name":"std_crypto_error::CryptoError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"secret","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":["crypto"],"caller_required_cap":["crypto"],"module_cap_ceiling":["crypto","rng"],"effects":["crypto"],"caller_required_effect":["crypto"],"effect_module_ceiling":["crypto","fail","rng"],"privileges":[{"name":"crypto.sign","params":[]}],"caller_required_privileges":[{"name":"crypto.sign","params":[]}],"module_privilege_ceiling":[{"name":"crypto.decrypt","params":[]},{"name":"crypto.encrypt","params":[]},{"name":"crypto.hash","params":[]},{"name":"crypto.kdf","params":[]},{"name":"crypto.key_exchange","params":[]},{"name":"crypto.mac","params":[]},{"name":"crypto.sign","params":[]},{"name":"crypto.verify","params":[]},{"name":"rng.bytes","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_crypto_asym.pia","hash":"sha256:ecd2e66393086aa5bc256d744884090943f2cccdb248e89f89acb4101c53fe2b"},{"kind":"function","name":"ed25519_sign","extern":null,"type_signature":"(str, str) -> result[str, std_crypto_error::CryptoError]","return_type":{"kind":"result","ok":{"kind":"str"},"error":{"kind":"named","name":"std_crypto_error::CryptoError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"secret","type":{"kind":"str"},"has_default":false,"default":null},{"name":"message","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":["crypto"],"caller_required_cap":["crypto"],"module_cap_ceiling":["crypto","rng"],"effects":["crypto"],"caller_required_effect":["crypto"],"effect_module_ceiling":["crypto","fail","rng"],"privileges":[{"name":"crypto.sign","params":[]}],"caller_required_privileges":[{"name":"crypto.sign","params":[]}],"module_privilege_ceiling":[{"name":"crypto.decrypt","params":[]},{"name":"crypto.encrypt","params":[]},{"name":"crypto.hash","params":[]},{"name":"crypto.kdf","params":[]},{"name":"crypto.key_exchange","params":[]},{"name":"crypto.mac","params":[]},{"name":"crypto.sign","params":[]},{"name":"crypto.verify","params":[]},{"name":"rng.bytes","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_crypto_asym.pia","hash":"sha256:ecd2e66393086aa5bc256d744884090943f2cccdb248e89f89acb4101c53fe2b"},{"kind":"function","name":"ed25519_verify","extern":null,"type_signature":"(str, str, str) -> bool","return_type":{"kind":"bool"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"public","type":{"kind":"str"},"has_default":false,"default":null},{"name":"message","type":{"kind":"str"},"has_default":false,"default":null},{"name":"signature","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":["crypto"],"caller_required_cap":["crypto"],"module_cap_ceiling":["crypto","rng"],"effects":["crypto"],"caller_required_effect":["crypto"],"effect_module_ceiling":["crypto","fail","rng"],"privileges":[{"name":"crypto.verify","params":[]}],"caller_required_privileges":[{"name":"crypto.verify","params":[]}],"module_privilege_ceiling":[{"name":"crypto.decrypt","params":[]},{"name":"crypto.encrypt","params":[]},{"name":"crypto.hash","params":[]},{"name":"crypto.kdf","params":[]},{"name":"crypto.key_exchange","params":[]},{"name":"crypto.mac","params":[]},{"name":"crypto.sign","params":[]},{"name":"crypto.verify","params":[]},{"name":"rng.bytes","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_crypto_asym.pia","hash":"sha256:ecd2e66393086aa5bc256d744884090943f2cccdb248e89f89acb4101c53fe2b"},{"kind":"function","name":"x25519_public","extern":null,"type_signature":"(str) -> result[str, std_crypto_error::CryptoError]","return_type":{"kind":"result","ok":{"kind":"str"},"error":{"kind":"named","name":"std_crypto_error::CryptoError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"secret","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":["crypto"],"caller_required_cap":["crypto"],"module_cap_ceiling":["crypto","rng"],"effects":["crypto"],"caller_required_effect":["crypto"],"effect_module_ceiling":["crypto","fail","rng"],"privileges":[{"name":"crypto.key_exchange","params":[]}],"caller_required_privileges":[{"name":"crypto.key_exchange","params":[]}],"module_privilege_ceiling":[{"name":"crypto.decrypt","params":[]},{"name":"crypto.encrypt","params":[]},{"name":"crypto.hash","params":[]},{"name":"crypto.kdf","params":[]},{"name":"crypto.key_exchange","params":[]},{"name":"crypto.mac","params":[]},{"name":"crypto.sign","params":[]},{"name":"crypto.verify","params":[]},{"name":"rng.bytes","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_crypto_asym.pia","hash":"sha256:ecd2e66393086aa5bc256d744884090943f2cccdb248e89f89acb4101c53fe2b"},{"kind":"function","name":"x25519_shared","extern":null,"type_signature":"(str, str) -> result[str, std_crypto_error::CryptoError]","return_type":{"kind":"result","ok":{"kind":"str"},"error":{"kind":"named","name":"std_crypto_error::CryptoError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"secret","type":{"kind":"str"},"has_default":false,"default":null},{"name":"peer_public","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":["crypto"],"caller_required_cap":["crypto"],"module_cap_ceiling":["crypto","rng"],"effects":["crypto"],"caller_required_effect":["crypto"],"effect_module_ceiling":["crypto","fail","rng"],"privileges":[{"name":"crypto.key_exchange","params":[]}],"caller_required_privileges":[{"name":"crypto.key_exchange","params":[]}],"module_privilege_ceiling":[{"name":"crypto.decrypt","params":[]},{"name":"crypto.encrypt","params":[]},{"name":"crypto.hash","params":[]},{"name":"crypto.kdf","params":[]},{"name":"crypto.key_exchange","params":[]},{"name":"crypto.mac","params":[]},{"name":"crypto.sign","params":[]},{"name":"crypto.verify","params":[]},{"name":"rng.bytes","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_crypto_asym.pia","hash":"sha256:ecd2e66393086aa5bc256d744884090943f2cccdb248e89f89acb4101c53fe2b"}],"dependencies":["std_crypto_error::CryptoError"],"expose_list":["ed25519_public","ed25519_sign","ed25519_verify","ed25519_new_keypair","x25519_public","x25519_shared"],"confirm":[]}
```
