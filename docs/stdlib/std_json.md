# std_json

Checked Pia contract for `stdlib/std_json.pia`.

## Json

```pia
Json
```

## JsonError

```pia
JsonError
```

## as_bool

```pia
(std_json_value::Json) -> option[bool]
```

## as_float

```pia
(std_json_value::Json) -> option[float]
```

## as_int

```pia
(std_json_value::Json) -> option[int]
```

## as_list

```pia
(std_json_value::Json) -> option[list[std_json_value::Json]]
```

## as_object

```pia
(std_json_value::Json) -> option[list[(str, std_json_value::Json)]]
```

## as_str

```pia
(std_json_value::Json) -> option[str]
```

## dumps

```pia
(std_json_value::Json) -> str
```

## dumps_pretty

```pia
(std_json_value::Json) -> str
```

## field

```pia
(std_json_value::Json, str) -> option[std_json_value::Json]
```

## is_null

```pia
(std_json_value::Json) -> bool
```

## json_error_text

```pia
(std_json_value::JsonError) -> str
```

## parse

```pia
(str) -> result[std_json_value::Json, std_json_value::JsonError]
```

## Contract

```json
{"schema_version":"0.1","module":{"name":"std_json","version":"0.1.0","origin":"stdlib/std_json.pia","package":null,"hash":"sha256:076062d5c928d8b50cac964d33909005e6a0f8c88aa618f6100668f11bf63769","provenance_signature":null,"trust_root":null,"allowlist":[],"policy":{"no_expose_all":false,"no_expose_all_in_release":false,"require_trusted_imports":false,"no_ambient_capabilities":false,"no_dynamic_eval":false,"extra":[]}},"module_cap_ceiling":[],"module_effects":["fail"],"module_privileges":null,"trust":[],"exposed_items":[{"kind":"enum","name":"Json","type_signature":"Json","type_params":[],"type_param_constraints":[],"linear":false,"derive":[],"fields":[],"constructors":[{"name":"Null","params":[],"exposed":true},{"name":"Bool","params":[{"name":"value","type":{"kind":"bool"}}],"exposed":true},{"name":"Int","params":[{"name":"value","type":{"kind":"int"}}],"exposed":true},{"name":"Float","params":[{"name":"value","type":{"kind":"float"}}],"exposed":true},{"name":"Str","params":[{"name":"value","type":{"kind":"str"}}],"exposed":true},{"name":"List","params":[{"name":"value","type":{"kind":"list","element":{"kind":"named","name":"std_json_value::Json","args":[]}}}],"exposed":true},{"name":"Object","params":[{"name":"value","type":{"kind":"list","element":{"kind":"tuple","items":[{"kind":"str"},{"kind":"named","name":"std_json_value::Json","args":[]}]}}}],"exposed":true}],"origin":"stdlib/std_json.pia","hash":"sha256:076062d5c928d8b50cac964d33909005e6a0f8c88aa618f6100668f11bf63769"},{"kind":"enum","name":"JsonError","type_signature":"JsonError","type_params":[],"type_param_constraints":[],"linear":false,"derive":["show","eq"],"fields":[],"constructors":[{"name":"InvalidUnicodeEscape","params":[],"exposed":true},{"name":"UnpairedSurrogate","params":[],"exposed":true},{"name":"UnterminatedString","params":[],"exposed":true},{"name":"UnterminatedEscape","params":[],"exposed":true},{"name":"InvalidEscape","params":[],"exposed":true},{"name":"ControlCharacter","params":[],"exposed":true},{"name":"InvalidNumber","params":[{"name":"offset","type":{"kind":"int"}}],"exposed":true},{"name":"InvalidLiteral","params":[{"name":"offset","type":{"kind":"int"}}],"exposed":true},{"name":"UnterminatedArray","params":[],"exposed":true},{"name":"ExpectedArraySeparator","params":[{"name":"offset","type":{"kind":"int"}}],"exposed":true},{"name":"ExpectedObjectKey","params":[{"name":"offset","type":{"kind":"int"}}],"exposed":true},{"name":"ExpectedColon","params":[{"name":"offset","type":{"kind":"int"}}],"exposed":true},{"name":"UnterminatedObject","params":[],"exposed":true},{"name":"ExpectedObjectSeparator","params":[{"name":"offset","type":{"kind":"int"}}],"exposed":true},{"name":"NestingTooDeep","params":[],"exposed":true},{"name":"UnexpectedEnd","params":[],"exposed":true},{"name":"UnexpectedCharacter","params":[{"name":"offset","type":{"kind":"int"}}],"exposed":true},{"name":"TrailingCharacters","params":[{"name":"offset","type":{"kind":"int"}}],"exposed":true}],"origin":"stdlib/std_json.pia","hash":"sha256:076062d5c928d8b50cac964d33909005e6a0f8c88aa618f6100668f11bf63769"},{"kind":"function","name":"as_bool","extern":null,"type_signature":"(std_json_value::Json) -> option[bool]","return_type":{"kind":"option","element":{"kind":"bool"}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"named","name":"std_json_value::Json","args":[]},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_json.pia","hash":"sha256:076062d5c928d8b50cac964d33909005e6a0f8c88aa618f6100668f11bf63769"},{"kind":"function","name":"as_float","extern":null,"type_signature":"(std_json_value::Json) -> option[float]","return_type":{"kind":"option","element":{"kind":"float"}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"named","name":"std_json_value::Json","args":[]},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_json.pia","hash":"sha256:076062d5c928d8b50cac964d33909005e6a0f8c88aa618f6100668f11bf63769"},{"kind":"function","name":"as_int","extern":null,"type_signature":"(std_json_value::Json) -> option[int]","return_type":{"kind":"option","element":{"kind":"int"}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"named","name":"std_json_value::Json","args":[]},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_json.pia","hash":"sha256:076062d5c928d8b50cac964d33909005e6a0f8c88aa618f6100668f11bf63769"},{"kind":"function","name":"as_list","extern":null,"type_signature":"(std_json_value::Json) -> option[list[std_json_value::Json]]","return_type":{"kind":"option","element":{"kind":"list","element":{"kind":"named","name":"std_json_value::Json","args":[]}}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"named","name":"std_json_value::Json","args":[]},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_json.pia","hash":"sha256:076062d5c928d8b50cac964d33909005e6a0f8c88aa618f6100668f11bf63769"},{"kind":"function","name":"as_object","extern":null,"type_signature":"(std_json_value::Json) -> option[list[(str, std_json_value::Json)]]","return_type":{"kind":"option","element":{"kind":"list","element":{"kind":"tuple","items":[{"kind":"str"},{"kind":"named","name":"std_json_value::Json","args":[]}]}}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"named","name":"std_json_value::Json","args":[]},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_json.pia","hash":"sha256:076062d5c928d8b50cac964d33909005e6a0f8c88aa618f6100668f11bf63769"},{"kind":"function","name":"as_str","extern":null,"type_signature":"(std_json_value::Json) -> option[str]","return_type":{"kind":"option","element":{"kind":"str"}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"named","name":"std_json_value::Json","args":[]},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_json.pia","hash":"sha256:076062d5c928d8b50cac964d33909005e6a0f8c88aa618f6100668f11bf63769"},{"kind":"function","name":"dumps","extern":null,"type_signature":"(std_json_value::Json) -> str","return_type":{"kind":"str"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"named","name":"std_json_value::Json","args":[]},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":["fail"],"caller_required_effect":["fail"],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_json.pia","hash":"sha256:076062d5c928d8b50cac964d33909005e6a0f8c88aa618f6100668f11bf63769"},{"kind":"function","name":"dumps_pretty","extern":null,"type_signature":"(std_json_value::Json) -> str","return_type":{"kind":"str"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"named","name":"std_json_value::Json","args":[]},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":["fail"],"caller_required_effect":["fail"],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_json.pia","hash":"sha256:076062d5c928d8b50cac964d33909005e6a0f8c88aa618f6100668f11bf63769"},{"kind":"function","name":"field","extern":null,"type_signature":"(std_json_value::Json, str) -> option[std_json_value::Json]","return_type":{"kind":"option","element":{"kind":"named","name":"std_json_value::Json","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"named","name":"std_json_value::Json","args":[]},"has_default":false,"default":null},{"name":"name","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_json.pia","hash":"sha256:076062d5c928d8b50cac964d33909005e6a0f8c88aa618f6100668f11bf63769"},{"kind":"function","name":"is_null","extern":null,"type_signature":"(std_json_value::Json) -> bool","return_type":{"kind":"bool"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"named","name":"std_json_value::Json","args":[]},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_json.pia","hash":"sha256:076062d5c928d8b50cac964d33909005e6a0f8c88aa618f6100668f11bf63769"},{"kind":"function","name":"json_error_text","extern":null,"type_signature":"(std_json_value::JsonError) -> str","return_type":{"kind":"str"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"error","type":{"kind":"named","name":"std_json_value::JsonError","args":[]},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_json.pia","hash":"sha256:076062d5c928d8b50cac964d33909005e6a0f8c88aa618f6100668f11bf63769"},{"kind":"function","name":"parse","extern":null,"type_signature":"(str) -> result[std_json_value::Json, std_json_value::JsonError]","return_type":{"kind":"result","ok":{"kind":"named","name":"std_json_value::Json","args":[]},"error":{"kind":"named","name":"std_json_value::JsonError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"text","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_json.pia","hash":"sha256:076062d5c928d8b50cac964d33909005e6a0f8c88aa618f6100668f11bf63769"}],"dependencies":["std_json_value::Json","std_json_value::JsonError"],"expose_list":["Json","Null","Bool","Int","Float","Str","List","Object","JsonError","InvalidUnicodeEscape","UnpairedSurrogate","UnterminatedString","UnterminatedEscape","InvalidEscape","ControlCharacter","InvalidNumber","InvalidLiteral","UnterminatedArray","ExpectedArraySeparator","ExpectedObjectKey","ExpectedColon","UnterminatedObject","ExpectedObjectSeparator","NestingTooDeep","UnexpectedEnd","UnexpectedCharacter","TrailingCharacters","json_error_text","parse","dumps","dumps_pretty","is_null","as_bool","as_int","as_float","as_str","as_list","as_object","field"],"confirm":[]}
```
