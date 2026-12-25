# std_map

Checked Pia contract for `stdlib/std_map.pia`.

## contains_key

```pia
(map[K, V], K) -> bool
```

True when key is present.

## empty

```pia
() -> map[K, V]
```

The empty map.

## from_pairs

```pia
(list[(K, V)]) -> map[K, V]
```

Map built from pairs in order; later pairs win on duplicate keys.

## get

```pia
(map[K, V], K) -> option[V]
```

Value for key, or None when absent.

## is_empty

```pia
(map[K, V]) -> bool
```

True when the map has no entries.

## keys

```pia
(map[K, V]) -> list[K]
```

Keys in insertion order.

## put

```pia
(map[K, V], K, V) -> map[K, V]
```

Map with key -> entry inserted or replaced.

## remove

```pia
(map[K, V], K) -> map[K, V]
```

Map without key (unchanged when absent).

## size

```pia
(map[K, V]) -> int
```

Number of entries.

## values

```pia
(map[K, V]) -> list[V]
```

Values in insertion order.

## Contract

```json
{"schema_version":"0.1","module":{"name":"std_map","version":"0.1.0","origin":"stdlib/std_map.pia","package":null,"hash":"sha256:985c383b9d70c336714aacdacc9c1b2801a37af1c2113c0f14391560ce153eb0","provenance_signature":null,"trust_root":null,"allowlist":[],"policy":{"no_expose_all":false,"no_expose_all_in_release":false,"require_trusted_imports":false,"no_ambient_capabilities":false,"no_dynamic_eval":false,"extra":[]}},"module_cap_ceiling":[],"module_effects":[],"module_privileges":null,"trust":[],"exposed_items":[{"kind":"function","name":"contains_key","extern":null,"type_signature":"(map[K, V], K) -> bool","return_type":{"kind":"bool"},"type_params":["K","V"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[{"name":"K","constraints":["Eq"]}],"params":[{"name":"value","type":{"kind":"named","name":"map","args":[{"kind":"var","name":"K"},{"kind":"var","name":"V"}]},"has_default":false,"default":null},{"name":"key","type":{"kind":"var","name":"K"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":[],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_map.pia","hash":"sha256:985c383b9d70c336714aacdacc9c1b2801a37af1c2113c0f14391560ce153eb0"},{"kind":"function","name":"empty","extern":null,"type_signature":"() -> map[K, V]","return_type":{"kind":"named","name":"map","args":[{"kind":"var","name":"K"},{"kind":"var","name":"V"}]},"type_params":["K","V"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":[],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_map.pia","hash":"sha256:985c383b9d70c336714aacdacc9c1b2801a37af1c2113c0f14391560ce153eb0"},{"kind":"function","name":"from_pairs","extern":null,"type_signature":"(list[(K, V)]) -> map[K, V]","return_type":{"kind":"named","name":"map","args":[{"kind":"var","name":"K"},{"kind":"var","name":"V"}]},"type_params":["K","V"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[{"name":"K","constraints":["Eq"]}],"params":[{"name":"pairs","type":{"kind":"list","element":{"kind":"tuple","items":[{"kind":"var","name":"K"},{"kind":"var","name":"V"}]}},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":[],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_map.pia","hash":"sha256:985c383b9d70c336714aacdacc9c1b2801a37af1c2113c0f14391560ce153eb0"},{"kind":"function","name":"get","extern":null,"type_signature":"(map[K, V], K) -> option[V]","return_type":{"kind":"option","element":{"kind":"var","name":"V"}},"type_params":["K","V"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[{"name":"K","constraints":["Eq"]}],"params":[{"name":"value","type":{"kind":"named","name":"map","args":[{"kind":"var","name":"K"},{"kind":"var","name":"V"}]},"has_default":false,"default":null},{"name":"key","type":{"kind":"var","name":"K"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":[],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_map.pia","hash":"sha256:985c383b9d70c336714aacdacc9c1b2801a37af1c2113c0f14391560ce153eb0"},{"kind":"function","name":"is_empty","extern":null,"type_signature":"(map[K, V]) -> bool","return_type":{"kind":"bool"},"type_params":["K","V"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"named","name":"map","args":[{"kind":"var","name":"K"},{"kind":"var","name":"V"}]},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":[],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_map.pia","hash":"sha256:985c383b9d70c336714aacdacc9c1b2801a37af1c2113c0f14391560ce153eb0"},{"kind":"function","name":"keys","extern":null,"type_signature":"(map[K, V]) -> list[K]","return_type":{"kind":"list","element":{"kind":"var","name":"K"}},"type_params":["K","V"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"named","name":"map","args":[{"kind":"var","name":"K"},{"kind":"var","name":"V"}]},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":[],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_map.pia","hash":"sha256:985c383b9d70c336714aacdacc9c1b2801a37af1c2113c0f14391560ce153eb0"},{"kind":"function","name":"put","extern":null,"type_signature":"(map[K, V], K, V) -> map[K, V]","return_type":{"kind":"named","name":"map","args":[{"kind":"var","name":"K"},{"kind":"var","name":"V"}]},"type_params":["K","V"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[{"name":"K","constraints":["Eq"]}],"params":[{"name":"value","type":{"kind":"named","name":"map","args":[{"kind":"var","name":"K"},{"kind":"var","name":"V"}]},"has_default":false,"default":null},{"name":"key","type":{"kind":"var","name":"K"},"has_default":false,"default":null},{"name":"entry","type":{"kind":"var","name":"V"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":[],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_map.pia","hash":"sha256:985c383b9d70c336714aacdacc9c1b2801a37af1c2113c0f14391560ce153eb0"},{"kind":"function","name":"remove","extern":null,"type_signature":"(map[K, V], K) -> map[K, V]","return_type":{"kind":"named","name":"map","args":[{"kind":"var","name":"K"},{"kind":"var","name":"V"}]},"type_params":["K","V"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[{"name":"K","constraints":["Eq"]}],"params":[{"name":"value","type":{"kind":"named","name":"map","args":[{"kind":"var","name":"K"},{"kind":"var","name":"V"}]},"has_default":false,"default":null},{"name":"key","type":{"kind":"var","name":"K"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":[],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_map.pia","hash":"sha256:985c383b9d70c336714aacdacc9c1b2801a37af1c2113c0f14391560ce153eb0"},{"kind":"function","name":"size","extern":null,"type_signature":"(map[K, V]) -> int","return_type":{"kind":"int"},"type_params":["K","V"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"named","name":"map","args":[{"kind":"var","name":"K"},{"kind":"var","name":"V"}]},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":[],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_map.pia","hash":"sha256:985c383b9d70c336714aacdacc9c1b2801a37af1c2113c0f14391560ce153eb0"},{"kind":"function","name":"values","extern":null,"type_signature":"(map[K, V]) -> list[V]","return_type":{"kind":"list","element":{"kind":"var","name":"V"}},"type_params":["K","V"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"named","name":"map","args":[{"kind":"var","name":"K"},{"kind":"var","name":"V"}]},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":[],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_map.pia","hash":"sha256:985c383b9d70c336714aacdacc9c1b2801a37af1c2113c0f14391560ce153eb0"}],"dependencies":[],"expose_list":["Map","empty","get","put","remove","contains_key","keys","values","from_pairs","size","is_empty"],"confirm":[]}
```
