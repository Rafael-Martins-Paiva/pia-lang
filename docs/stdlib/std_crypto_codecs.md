# std_crypto_codecs

Checked Pia contract for `stdlib/std_crypto_codecs.pia`.

## _byte_at

```pia
(int) -> str
```

## _byte_value

```pia
(str) -> int
```

The table is the bytes 0..255 in order, so value lookup is a
binary search (same pattern as std_string__byte_value) instead
of a linear scan per byte.

## from_base64

```pia
(str) -> result[str, std_crypto_error::CryptoError]
```

Base64 decoding; bad characters/padding are Err(InvalidBase64[...]).

## from_hex

```pia
(str) -> result[str, std_crypto_error::CryptoError]
```

Hex decoding; odd length or non-hex characters are Err(InvalidHex).

## to_base64

```pia
(str) -> str
```

Standard base64 encoding with padding.

## to_hex

```pia
(str) -> str
```

Lowercase hex encoding.

## Contract

```json
{"schema_version":"0.1","module":{"name":"std_crypto_codecs","version":"0.1.0","origin":"stdlib/std_crypto_codecs.pia","package":null,"hash":"sha256:066ec5fed86cdccdcf608206975f225b41b54084a1a91c2927f41de134b5142f","provenance_signature":null,"trust_root":null,"allowlist":[],"policy":{"no_expose_all":false,"no_expose_all_in_release":false,"require_trusted_imports":false,"no_ambient_capabilities":false,"no_dynamic_eval":false,"extra":[]}},"module_cap_ceiling":[],"module_effects":["fail"],"module_privileges":null,"trust":[],"exposed_items":[{"kind":"function","name":"_byte_at","extern":null,"type_signature":"(int) -> str","return_type":{"kind":"str"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"index","type":{"kind":"int"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_crypto_codecs.pia","hash":"sha256:066ec5fed86cdccdcf608206975f225b41b54084a1a91c2927f41de134b5142f"},{"kind":"function","name":"_byte_value","extern":null,"type_signature":"(str) -> int","return_type":{"kind":"int"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"character","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_crypto_codecs.pia","hash":"sha256:066ec5fed86cdccdcf608206975f225b41b54084a1a91c2927f41de134b5142f"},{"kind":"function","name":"from_base64","extern":null,"type_signature":"(str) -> result[str, std_crypto_error::CryptoError]","return_type":{"kind":"result","ok":{"kind":"str"},"error":{"kind":"named","name":"std_crypto_error::CryptoError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"text","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_crypto_codecs.pia","hash":"sha256:066ec5fed86cdccdcf608206975f225b41b54084a1a91c2927f41de134b5142f"},{"kind":"function","name":"from_hex","extern":null,"type_signature":"(str) -> result[str, std_crypto_error::CryptoError]","return_type":{"kind":"result","ok":{"kind":"str"},"error":{"kind":"named","name":"std_crypto_error::CryptoError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"text","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_crypto_codecs.pia","hash":"sha256:066ec5fed86cdccdcf608206975f225b41b54084a1a91c2927f41de134b5142f"},{"kind":"function","name":"to_base64","extern":null,"type_signature":"(str) -> str","return_type":{"kind":"str"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"data","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_crypto_codecs.pia","hash":"sha256:066ec5fed86cdccdcf608206975f225b41b54084a1a91c2927f41de134b5142f"},{"kind":"function","name":"to_hex","extern":null,"type_signature":"(str) -> str","return_type":{"kind":"str"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"data","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_crypto_codecs.pia","hash":"sha256:066ec5fed86cdccdcf608206975f225b41b54084a1a91c2927f41de134b5142f"}],"dependencies":["std_crypto_error::CryptoError"],"expose_list":["to_hex","from_hex","to_base64","from_base64","_byte_at","_byte_value"],"confirm":[]}
```
