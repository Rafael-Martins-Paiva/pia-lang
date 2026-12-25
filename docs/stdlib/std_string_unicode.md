# std_string_unicode

Checked Pia contract for `stdlib/std_string_unicode.pia`.

## UnicodeError

```pia
UnicodeError
```

Typed unicode errors (ADR 0007 section 2).

## char_count

```pia
(str) -> int
```

Number of UTF-8 codepoints (invalid bytes count one each).

## codepoints

```pia
(str) -> list[int]
```

Unicode codepoints of the UTF-8 text; invalid bytes decode as their byte value.

## from_codepoints

```pia
(list[int]) -> result[str, std_string_unicode::UnicodeError]
```

Encode codepoints as UTF-8; Err(InvalidCodepoint) for surrogates or out-of-range values.

## lower_unicode

```pia
(str) -> str
```

Unicode-aware case mapping for the ranges above (ASCII, Latin-1
Supplement, Latin Extended-A alternating pairs, Greek, Cyrillic).
Characters outside those ranges — and invalid UTF-8 bytes — pass
through unchanged, byte for byte. Context-sensitive mappings
(final sigma, Turkish i) are not applied.
Unicode-aware lowercase (per-codepoint simple case mapping).

## unicode_error_text

```pia
(std_string_unicode::UnicodeError) -> str
```

Canonical message for a UnicodeError.

## upper_unicode

```pia
(str) -> str
```

Unicode-aware uppercase (per-codepoint simple case mapping).

## utf8_valid

```pia
(str) -> bool
```

True when the string is well-formed UTF-8 (no surrogates/overlong forms).

## Contract

```json
{"schema_version":"0.1","module":{"name":"std_string_unicode","version":"0.1.0","origin":"stdlib/std_string_unicode.pia","package":null,"hash":"sha256:41622c9feccb3c79530c31c2a5fc4ef1400fe97396e3d3ce0d6a2f9c7f523bbc","provenance_signature":null,"trust_root":null,"allowlist":[],"policy":{"no_expose_all":false,"no_expose_all_in_release":false,"require_trusted_imports":false,"no_ambient_capabilities":false,"no_dynamic_eval":false,"extra":[]}},"module_cap_ceiling":[],"module_effects":["fail"],"module_privileges":null,"trust":[],"exposed_items":[{"kind":"enum","name":"UnicodeError","type_signature":"UnicodeError","type_params":[],"type_param_constraints":[],"linear":false,"derive":["show","eq"],"fields":[],"constructors":[{"name":"InvalidCodepoint","params":[{"name":"codepoint","type":{"kind":"int"}}],"exposed":true}],"origin":"stdlib/std_string_unicode.pia","hash":"sha256:41622c9feccb3c79530c31c2a5fc4ef1400fe97396e3d3ce0d6a2f9c7f523bbc"},{"kind":"function","name":"char_count","extern":null,"type_signature":"(str) -> int","return_type":{"kind":"int"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"text","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_string_unicode.pia","hash":"sha256:41622c9feccb3c79530c31c2a5fc4ef1400fe97396e3d3ce0d6a2f9c7f523bbc"},{"kind":"function","name":"codepoints","extern":null,"type_signature":"(str) -> list[int]","return_type":{"kind":"list","element":{"kind":"int"}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"text","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_string_unicode.pia","hash":"sha256:41622c9feccb3c79530c31c2a5fc4ef1400fe97396e3d3ce0d6a2f9c7f523bbc"},{"kind":"function","name":"from_codepoints","extern":null,"type_signature":"(list[int]) -> result[str, std_string_unicode::UnicodeError]","return_type":{"kind":"result","ok":{"kind":"str"},"error":{"kind":"named","name":"std_string_unicode::UnicodeError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"values","type":{"kind":"list","element":{"kind":"int"}},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_string_unicode.pia","hash":"sha256:41622c9feccb3c79530c31c2a5fc4ef1400fe97396e3d3ce0d6a2f9c7f523bbc"},{"kind":"function","name":"lower_unicode","extern":null,"type_signature":"(str) -> str","return_type":{"kind":"str"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"text","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_string_unicode.pia","hash":"sha256:41622c9feccb3c79530c31c2a5fc4ef1400fe97396e3d3ce0d6a2f9c7f523bbc"},{"kind":"function","name":"unicode_error_text","extern":null,"type_signature":"(std_string_unicode::UnicodeError) -> str","return_type":{"kind":"str"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"error","type":{"kind":"named","name":"std_string_unicode::UnicodeError","args":[]},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_string_unicode.pia","hash":"sha256:41622c9feccb3c79530c31c2a5fc4ef1400fe97396e3d3ce0d6a2f9c7f523bbc"},{"kind":"function","name":"upper_unicode","extern":null,"type_signature":"(str) -> str","return_type":{"kind":"str"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"text","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_string_unicode.pia","hash":"sha256:41622c9feccb3c79530c31c2a5fc4ef1400fe97396e3d3ce0d6a2f9c7f523bbc"},{"kind":"function","name":"utf8_valid","extern":null,"type_signature":"(str) -> bool","return_type":{"kind":"bool"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"text","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_string_unicode.pia","hash":"sha256:41622c9feccb3c79530c31c2a5fc4ef1400fe97396e3d3ce0d6a2f9c7f523bbc"}],"dependencies":["std_string_unicode::UnicodeError"],"expose_list":["UnicodeError","InvalidCodepoint","unicode_error_text","codepoints","char_count","utf8_valid","from_codepoints","lower_unicode","upper_unicode"],"confirm":[]}
```
