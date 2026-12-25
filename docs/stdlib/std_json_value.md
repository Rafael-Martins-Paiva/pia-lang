# std_json_value

Checked Pia contract for `stdlib/std_json_value.pia`.

## Json

```pia
Json
```

JSON value tree: Null/Bool/Int/Float/Str/List/Object (object members keep order, duplicates allowed).

## JsonError

```pia
JsonError
```

Typed parse errors (ADR 0007 section 2); offsets are byte
positions in the input, matching the historical messages that
json_error_text reproduces verbatim.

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

## _encode_utf8

```pia
(int) -> str
```

## _hex_digit

```pia
(int) -> str
```

## as_bool

```pia
(std_json_value::Json) -> option[bool]
```

The bool payload, or None for other variants.

## as_float

```pia
(std_json_value::Json) -> option[float]
```

The float payload (Int converts), or None for other variants.

## as_int

```pia
(std_json_value::Json) -> option[int]
```

The int payload, or None for other variants.

## as_list

```pia
(std_json_value::Json) -> option[list[std_json_value::Json]]
```

The list payload, or None for other variants.

## as_object

```pia
(std_json_value::Json) -> option[list[(str, std_json_value::Json)]]
```

The member list payload, or None for other variants.

## as_str

```pia
(std_json_value::Json) -> option[str]
```

The string payload, or None for other variants.

## field

```pia
(std_json_value::Json, str) -> option[std_json_value::Json]
```

First member with the given key in an Object, or None.

## is_null

```pia
(std_json_value::Json) -> bool
```

True when the value is Null.

## json_error_text

```pia
(std_json_value::JsonError) -> str
```

Canonical message for a JsonError, including byte offsets where present.

## Contract

```json
{"schema_version":"0.1","module":{"name":"std_json_value","version":"0.1.0","origin":"stdlib/std_json_value.pia","package":null,"hash":"sha256:d4036ac8c928fa9993a56813169710b4b62485b19361c383ec0424611824f1c7","provenance_signature":null,"trust_root":null,"allowlist":[],"policy":{"no_expose_all":false,"no_expose_all_in_release":false,"require_trusted_imports":false,"no_ambient_capabilities":false,"no_dynamic_eval":false,"extra":[]}},"module_cap_ceiling":[],"module_effects":["fail"],"module_privileges":null,"trust":[],"exposed_items":[{"kind":"enum","name":"Json","type_signature":"Json","type_params":[],"type_param_constraints":[],"linear":false,"derive":[],"fields":[],"constructors":[{"name":"Null","params":[],"exposed":true},{"name":"Bool","params":[{"name":"value","type":{"kind":"bool"}}],"exposed":true},{"name":"Int","params":[{"name":"value","type":{"kind":"int"}}],"exposed":true},{"name":"Float","params":[{"name":"value","type":{"kind":"float"}}],"exposed":true},{"name":"Str","params":[{"name":"value","type":{"kind":"str"}}],"exposed":true},{"name":"List","params":[{"name":"value","type":{"kind":"list","element":{"kind":"named","name":"std_json_value::Json","args":[]}}}],"exposed":true},{"name":"Object","params":[{"name":"value","type":{"kind":"list","element":{"kind":"tuple","items":[{"kind":"str"},{"kind":"named","name":"std_json_value::Json","args":[]}]}}}],"exposed":true}],"origin":"stdlib/std_json_value.pia","hash":"sha256:d4036ac8c928fa9993a56813169710b4b62485b19361c383ec0424611824f1c7"},{"kind":"enum","name":"JsonError","type_signature":"JsonError","type_params":[],"type_param_constraints":[],"linear":false,"derive":["show","eq"],"fields":[],"constructors":[{"name":"InvalidUnicodeEscape","params":[],"exposed":true},{"name":"UnpairedSurrogate","params":[],"exposed":true},{"name":"UnterminatedString","params":[],"exposed":true},{"name":"UnterminatedEscape","params":[],"exposed":true},{"name":"InvalidEscape","params":[],"exposed":true},{"name":"ControlCharacter","params":[],"exposed":true},{"name":"InvalidNumber","params":[{"name":"offset","type":{"kind":"int"}}],"exposed":true},{"name":"InvalidLiteral","params":[{"name":"offset","type":{"kind":"int"}}],"exposed":true},{"name":"UnterminatedArray","params":[],"exposed":true},{"name":"ExpectedArraySeparator","params":[{"name":"offset","type":{"kind":"int"}}],"exposed":true},{"name":"ExpectedObjectKey","params":[{"name":"offset","type":{"kind":"int"}}],"exposed":true},{"name":"ExpectedColon","params":[{"name":"offset","type":{"kind":"int"}}],"exposed":true},{"name":"UnterminatedObject","params":[],"exposed":true},{"name":"ExpectedObjectSeparator","params":[{"name":"offset","type":{"kind":"int"}}],"exposed":true},{"name":"NestingTooDeep","params":[],"exposed":true},{"name":"UnexpectedEnd","params":[],"exposed":true},{"name":"UnexpectedCharacter","params":[{"name":"offset","type":{"kind":"int"}}],"exposed":true},{"name":"TrailingCharacters","params":[{"name":"offset","type":{"kind":"int"}}],"exposed":true}],"origin":"stdlib/std_json_value.pia","hash":"sha256:d4036ac8c928fa9993a56813169710b4b62485b19361c383ec0424611824f1c7"},{"kind":"function","name":"_byte_at","extern":null,"type_signature":"(int) -> str","return_type":{"kind":"str"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"index","type":{"kind":"int"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_json_value.pia","hash":"sha256:d4036ac8c928fa9993a56813169710b4b62485b19361c383ec0424611824f1c7"},{"kind":"function","name":"_byte_value","extern":null,"type_signature":"(str) -> int","return_type":{"kind":"int"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"character","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_json_value.pia","hash":"sha256:d4036ac8c928fa9993a56813169710b4b62485b19361c383ec0424611824f1c7"},{"kind":"function","name":"_encode_utf8","extern":null,"type_signature":"(int) -> str","return_type":{"kind":"str"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"codepoint","type":{"kind":"int"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_json_value.pia","hash":"sha256:d4036ac8c928fa9993a56813169710b4b62485b19361c383ec0424611824f1c7"},{"kind":"function","name":"_hex_digit","extern":null,"type_signature":"(int) -> str","return_type":{"kind":"str"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"int"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_json_value.pia","hash":"sha256:d4036ac8c928fa9993a56813169710b4b62485b19361c383ec0424611824f1c7"},{"kind":"function","name":"as_bool","extern":null,"type_signature":"(std_json_value::Json) -> option[bool]","return_type":{"kind":"option","element":{"kind":"bool"}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"named","name":"std_json_value::Json","args":[]},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_json_value.pia","hash":"sha256:d4036ac8c928fa9993a56813169710b4b62485b19361c383ec0424611824f1c7"},{"kind":"function","name":"as_float","extern":null,"type_signature":"(std_json_value::Json) -> option[float]","return_type":{"kind":"option","element":{"kind":"float"}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"named","name":"std_json_value::Json","args":[]},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_json_value.pia","hash":"sha256:d4036ac8c928fa9993a56813169710b4b62485b19361c383ec0424611824f1c7"},{"kind":"function","name":"as_int","extern":null,"type_signature":"(std_json_value::Json) -> option[int]","return_type":{"kind":"option","element":{"kind":"int"}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"named","name":"std_json_value::Json","args":[]},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_json_value.pia","hash":"sha256:d4036ac8c928fa9993a56813169710b4b62485b19361c383ec0424611824f1c7"},{"kind":"function","name":"as_list","extern":null,"type_signature":"(std_json_value::Json) -> option[list[std_json_value::Json]]","return_type":{"kind":"option","element":{"kind":"list","element":{"kind":"named","name":"std_json_value::Json","args":[]}}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"named","name":"std_json_value::Json","args":[]},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_json_value.pia","hash":"sha256:d4036ac8c928fa9993a56813169710b4b62485b19361c383ec0424611824f1c7"},{"kind":"function","name":"as_object","extern":null,"type_signature":"(std_json_value::Json) -> option[list[(str, std_json_value::Json)]]","return_type":{"kind":"option","element":{"kind":"list","element":{"kind":"tuple","items":[{"kind":"str"},{"kind":"named","name":"std_json_value::Json","args":[]}]}}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"named","name":"std_json_value::Json","args":[]},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_json_value.pia","hash":"sha256:d4036ac8c928fa9993a56813169710b4b62485b19361c383ec0424611824f1c7"},{"kind":"function","name":"as_str","extern":null,"type_signature":"(std_json_value::Json) -> option[str]","return_type":{"kind":"option","element":{"kind":"str"}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"named","name":"std_json_value::Json","args":[]},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_json_value.pia","hash":"sha256:d4036ac8c928fa9993a56813169710b4b62485b19361c383ec0424611824f1c7"},{"kind":"function","name":"field","extern":null,"type_signature":"(std_json_value::Json, str) -> option[std_json_value::Json]","return_type":{"kind":"option","element":{"kind":"named","name":"std_json_value::Json","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"named","name":"std_json_value::Json","args":[]},"has_default":false,"default":null},{"name":"name","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_json_value.pia","hash":"sha256:d4036ac8c928fa9993a56813169710b4b62485b19361c383ec0424611824f1c7"},{"kind":"function","name":"is_null","extern":null,"type_signature":"(std_json_value::Json) -> bool","return_type":{"kind":"bool"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"named","name":"std_json_value::Json","args":[]},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_json_value.pia","hash":"sha256:d4036ac8c928fa9993a56813169710b4b62485b19361c383ec0424611824f1c7"},{"kind":"function","name":"json_error_text","extern":null,"type_signature":"(std_json_value::JsonError) -> str","return_type":{"kind":"str"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"error","type":{"kind":"named","name":"std_json_value::JsonError","args":[]},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_json_value.pia","hash":"sha256:d4036ac8c928fa9993a56813169710b4b62485b19361c383ec0424611824f1c7"}],"dependencies":["std_json_value::Json","std_json_value::JsonError"],"expose_list":["Json","Null","Bool","Int","Float","Str","List","Object","JsonError","InvalidUnicodeEscape","UnpairedSurrogate","UnterminatedString","UnterminatedEscape","InvalidEscape","ControlCharacter","InvalidNumber","InvalidLiteral","UnterminatedArray","ExpectedArraySeparator","ExpectedObjectKey","ExpectedColon","UnterminatedObject","ExpectedObjectSeparator","NestingTooDeep","UnexpectedEnd","UnexpectedCharacter","TrailingCharacters","json_error_text","is_null","as_bool","as_int","as_float","as_str","as_list","as_object","field","_byte_at","_byte_value","_hex_digit","_encode_utf8"],"confirm":[]}
```
