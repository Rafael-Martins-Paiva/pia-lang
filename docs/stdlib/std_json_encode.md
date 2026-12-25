# std_json_encode

Checked Pia contract for `stdlib/std_json_encode.pia`.

## dumps

```pia
(std_json_value::Json) -> str
```

Compact JSON encoding. Panics on non-finite floats and excessive nesting.

## dumps_pretty

```pia
(std_json_value::Json) -> str
```

Indented JSON encoding. Panics on non-finite floats and excessive nesting.

## Contract

```json
{"schema_version":"0.1","module":{"name":"std_json_encode","version":"0.1.0","origin":"stdlib/std_json_encode.pia","package":null,"hash":"sha256:b0c2beff4da3079240c206ea949bb214d6b5fd470092857ed9ee84c79dbf790c","provenance_signature":null,"trust_root":null,"allowlist":[],"policy":{"no_expose_all":false,"no_expose_all_in_release":false,"require_trusted_imports":false,"no_ambient_capabilities":false,"no_dynamic_eval":false,"extra":[]}},"module_cap_ceiling":[],"module_effects":["fail"],"module_privileges":null,"trust":[],"exposed_items":[{"kind":"function","name":"dumps","extern":null,"type_signature":"(std_json_value::Json) -> str","return_type":{"kind":"str"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"named","name":"std_json_value::Json","args":[]},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":["fail"],"caller_required_effect":["fail"],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_json_encode.pia","hash":"sha256:b0c2beff4da3079240c206ea949bb214d6b5fd470092857ed9ee84c79dbf790c"},{"kind":"function","name":"dumps_pretty","extern":null,"type_signature":"(std_json_value::Json) -> str","return_type":{"kind":"str"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"named","name":"std_json_value::Json","args":[]},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":["fail"],"caller_required_effect":["fail"],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_json_encode.pia","hash":"sha256:b0c2beff4da3079240c206ea949bb214d6b5fd470092857ed9ee84c79dbf790c"}],"dependencies":["std_json_value::Json"],"expose_list":["dumps","dumps_pretty"],"confirm":[]}
```
