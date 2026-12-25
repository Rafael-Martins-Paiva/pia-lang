# std_net_url

Checked Pia contract for `stdlib/std_net_url.pia`.

## _contains_char

```pia
(str, str) -> bool
```

## _find_char

```pia
(str, str, int) -> int
```

## _find_text

```pia
(str, str, int) -> int
```

## _parse_hex

```pia
(str) -> option[int]
```

## _parse_uint

```pia
(str) -> option[int]
```

## header_value

```pia
(list[(str, str)], str) -> option[str]
```

First header value with the given name (case-insensitive), or None.

## parse_url

```pia
(str) -> result[std_net_url::Url, std_net_socket::NetError]
```

Parse an http:// URL into Url; https and malformed authorities are Err(InvalidUrl).

## Url

```pia
Url
```

Parsed http URL: host, port (default 80), and path (default '/').

## Contract

```json
{"schema_version":"0.1","module":{"name":"std_net_url","version":"0.1.0","origin":"stdlib/std_net_url.pia","package":null,"hash":"sha256:f4e3e45d9b75f1fa7eb69443dced6b67edbba6d22fe45090e775bf13b4f52ed4","provenance_signature":null,"trust_root":null,"allowlist":[],"policy":{"no_expose_all":false,"no_expose_all_in_release":false,"require_trusted_imports":false,"no_ambient_capabilities":false,"no_dynamic_eval":false,"extra":[]}},"module_cap_ceiling":[],"module_effects":["fail"],"module_privileges":null,"trust":[],"exposed_items":[{"kind":"function","name":"_contains_char","extern":null,"type_signature":"(str, str) -> bool","return_type":{"kind":"bool"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"text","type":{"kind":"str"},"has_default":false,"default":null},{"name":"character","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_net_url.pia","hash":"sha256:f4e3e45d9b75f1fa7eb69443dced6b67edbba6d22fe45090e775bf13b4f52ed4"},{"kind":"function","name":"_find_char","extern":null,"type_signature":"(str, str, int) -> int","return_type":{"kind":"int"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"text","type":{"kind":"str"},"has_default":false,"default":null},{"name":"character","type":{"kind":"str"},"has_default":false,"default":null},{"name":"start","type":{"kind":"int"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_net_url.pia","hash":"sha256:f4e3e45d9b75f1fa7eb69443dced6b67edbba6d22fe45090e775bf13b4f52ed4"},{"kind":"function","name":"_find_text","extern":null,"type_signature":"(str, str, int) -> int","return_type":{"kind":"int"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"text","type":{"kind":"str"},"has_default":false,"default":null},{"name":"needle","type":{"kind":"str"},"has_default":false,"default":null},{"name":"start","type":{"kind":"int"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_net_url.pia","hash":"sha256:f4e3e45d9b75f1fa7eb69443dced6b67edbba6d22fe45090e775bf13b4f52ed4"},{"kind":"function","name":"_parse_hex","extern":null,"type_signature":"(str) -> option[int]","return_type":{"kind":"option","element":{"kind":"int"}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"text","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_net_url.pia","hash":"sha256:f4e3e45d9b75f1fa7eb69443dced6b67edbba6d22fe45090e775bf13b4f52ed4"},{"kind":"function","name":"_parse_uint","extern":null,"type_signature":"(str) -> option[int]","return_type":{"kind":"option","element":{"kind":"int"}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"text","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_net_url.pia","hash":"sha256:f4e3e45d9b75f1fa7eb69443dced6b67edbba6d22fe45090e775bf13b4f52ed4"},{"kind":"function","name":"header_value","extern":null,"type_signature":"(list[(str, str)], str) -> option[str]","return_type":{"kind":"option","element":{"kind":"str"}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"headers","type":{"kind":"list","element":{"kind":"tuple","items":[{"kind":"str"},{"kind":"str"}]}},"has_default":false,"default":null},{"name":"name","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_net_url.pia","hash":"sha256:f4e3e45d9b75f1fa7eb69443dced6b67edbba6d22fe45090e775bf13b4f52ed4"},{"kind":"function","name":"parse_url","extern":null,"type_signature":"(str) -> result[std_net_url::Url, std_net_socket::NetError]","return_type":{"kind":"result","ok":{"kind":"named","name":"std_net_url::Url","args":[]},"error":{"kind":"named","name":"std_net_socket::NetError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"text","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_net_url.pia","hash":"sha256:f4e3e45d9b75f1fa7eb69443dced6b67edbba6d22fe45090e775bf13b4f52ed4"},{"kind":"record","name":"Url","type_signature":"Url","type_params":[],"type_param_constraints":[],"linear":false,"derive":[],"fields":[{"name":"host","type":{"kind":"str"},"exposed":true,"has_default":false,"default":null},{"name":"port","type":{"kind":"int"},"exposed":true,"has_default":false,"default":null},{"name":"path","type":{"kind":"str"},"exposed":true,"has_default":false,"default":null}],"constructors":[{"name":"Url","params":[{"name":"host","type":{"kind":"str"},"has_default":false,"default":null},{"name":"port","type":{"kind":"int"},"has_default":false,"default":null},{"name":"path","type":{"kind":"str"},"has_default":false,"default":null}],"exposed":true}],"origin":"stdlib/std_net_url.pia","hash":"sha256:f4e3e45d9b75f1fa7eb69443dced6b67edbba6d22fe45090e775bf13b4f52ed4"}],"dependencies":["std_net_socket::NetError","std_net_url::Url"],"expose_list":["Url","parse_url","header_value","_parse_uint","_parse_hex","_find_char","_contains_char","_find_text"],"confirm":[]}
```
