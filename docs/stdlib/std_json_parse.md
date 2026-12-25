# std_json_parse

Checked Pia contract for `stdlib/std_json_parse.pia`.

## parse

```pia
(str) -> result[std_json_value::Json, std_json_value::JsonError]
```

Parse JSON text (depth-limited); malformed input is Err(JsonError), never a panic.

## Contract

```json
{"schema_version":"0.1","module":{"name":"std_json_parse","version":"0.1.0","origin":"stdlib/std_json_parse.pia","package":null,"hash":"sha256:c83afbef012c2abcf828590c808a57a594e7583f9b52d2f6e5ca0b3a59e301d2","provenance_signature":null,"trust_root":null,"allowlist":[],"policy":{"no_expose_all":false,"no_expose_all_in_release":false,"require_trusted_imports":false,"no_ambient_capabilities":false,"no_dynamic_eval":false,"extra":[]}},"module_cap_ceiling":[],"module_effects":["fail"],"module_privileges":null,"trust":[],"exposed_items":[{"kind":"function","name":"parse","extern":null,"type_signature":"(str) -> result[std_json_value::Json, std_json_value::JsonError]","return_type":{"kind":"result","ok":{"kind":"named","name":"std_json_value::Json","args":[]},"error":{"kind":"named","name":"std_json_value::JsonError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"text","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_json_parse.pia","hash":"sha256:c83afbef012c2abcf828590c808a57a594e7583f9b52d2f6e5ca0b3a59e301d2"}],"dependencies":["std_json_value::Json","std_json_value::JsonError"],"expose_list":["parse"],"confirm":[]}
```
