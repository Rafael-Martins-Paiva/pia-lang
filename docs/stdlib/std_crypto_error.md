# std_crypto_error

Checked Pia contract for `stdlib/std_crypto_error.pia`.

## CryptoError

```pia
CryptoError
```

Typed crypto errors (ADR 0007 section 2). Runtime primitives
report stable English messages; the classifier maps them to
variants and keeps anything else verbatim in Other.

## _classify_crypto_error

```pia
(str) -> std_crypto_error::CryptoError
```

## _map_crypto_error

```pia
(result[T, str]) -> result[T, std_crypto_error::CryptoError]
```

## crypto_error_text

```pia
(std_crypto_error::CryptoError) -> str
```

Canonical message for a CryptoError (Other passes the runtime message through).

## Contract

```json
{"schema_version":"0.1","module":{"name":"std_crypto_error","version":"0.1.0","origin":"stdlib/std_crypto_error.pia","package":null,"hash":"sha256:070c4299046b3fb9f621f28e59aaa92605e4c4d69f15d1400ae1fafb2980c2e5","provenance_signature":null,"trust_root":null,"allowlist":[],"policy":{"no_expose_all":false,"no_expose_all_in_release":false,"require_trusted_imports":false,"no_ambient_capabilities":false,"no_dynamic_eval":false,"extra":[]}},"module_cap_ceiling":[],"module_effects":["fail"],"module_privileges":null,"trust":[],"exposed_items":[{"kind":"enum","name":"CryptoError","type_signature":"CryptoError","type_params":[],"type_param_constraints":[],"linear":false,"derive":["show","eq"],"fields":[],"constructors":[{"name":"InvalidKeySize","params":[],"exposed":true},{"name":"InvalidNonceSize","params":[],"exposed":true},{"name":"InvalidTagSize","params":[],"exposed":true},{"name":"AuthenticationFailed","params":[],"exposed":true},{"name":"CiphertextTooShort","params":[],"exposed":true},{"name":"InvalidLength","params":[],"exposed":true},{"name":"InvalidHex","params":[],"exposed":true},{"name":"InvalidBase64","params":[],"exposed":true},{"name":"InvalidBase64Padding","params":[],"exposed":true},{"name":"InvalidContext","params":[],"exposed":true},{"name":"TooManyContexts","params":[],"exposed":true},{"name":"LibraryUnavailable","params":[],"exposed":true},{"name":"RandomUnavailable","params":[],"exposed":true},{"name":"Other","params":[{"name":"message","type":{"kind":"str"}}],"exposed":true}],"origin":"stdlib/std_crypto_error.pia","hash":"sha256:070c4299046b3fb9f621f28e59aaa92605e4c4d69f15d1400ae1fafb2980c2e5"},{"kind":"function","name":"_classify_crypto_error","extern":null,"type_signature":"(str) -> std_crypto_error::CryptoError","return_type":{"kind":"named","name":"std_crypto_error::CryptoError","args":[]},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"text","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_crypto_error.pia","hash":"sha256:070c4299046b3fb9f621f28e59aaa92605e4c4d69f15d1400ae1fafb2980c2e5"},{"kind":"function","name":"_map_crypto_error","extern":null,"type_signature":"(result[T, str]) -> result[T, std_crypto_error::CryptoError]","return_type":{"kind":"result","ok":{"kind":"var","name":"T"},"error":{"kind":"named","name":"std_crypto_error::CryptoError","args":[]}},"type_params":["T"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"result","ok":{"kind":"var","name":"T"},"error":{"kind":"str"}},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_crypto_error.pia","hash":"sha256:070c4299046b3fb9f621f28e59aaa92605e4c4d69f15d1400ae1fafb2980c2e5"},{"kind":"function","name":"crypto_error_text","extern":null,"type_signature":"(std_crypto_error::CryptoError) -> str","return_type":{"kind":"str"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"error","type":{"kind":"named","name":"std_crypto_error::CryptoError","args":[]},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_crypto_error.pia","hash":"sha256:070c4299046b3fb9f621f28e59aaa92605e4c4d69f15d1400ae1fafb2980c2e5"}],"dependencies":["std_crypto_error::CryptoError"],"expose_list":["CryptoError","InvalidKeySize","InvalidNonceSize","InvalidTagSize","AuthenticationFailed","CiphertextTooShort","InvalidLength","InvalidHex","InvalidBase64","InvalidBase64Padding","InvalidContext","TooManyContexts","LibraryUnavailable","RandomUnavailable","Other","crypto_error_text","_map_crypto_error","_classify_crypto_error"],"confirm":[]}
```
