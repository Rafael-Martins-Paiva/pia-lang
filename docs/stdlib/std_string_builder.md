# std_string_builder

Checked Pia contract for `stdlib/std_string_builder.pia`.

## builder_build

```pia
(std_string_builder::StringBuilder) -> str
```

Snapshot the accumulated text; the builder stays usable afterwards.

## builder_len

```pia
(std_string_builder::StringBuilder) -> int
```

Current accumulated length in bytes.

## builder_push

```pia
(std_string_builder::StringBuilder, str) -> unit
```

Append a chunk to the builder.

## new_builder

```pia
() -> std_string_builder::StringBuilder
```

New empty StringBuilder (amortized-linear pushes).

## slice

```pia
(str, int, int) -> str
```

Byte substring value[start:stop], clamped to bounds (negative start becomes 0).

## StringBuilder

```pia
StringBuilder
```

Linear-time string assembly. The builder wraps a runtime buffer:
pushes are amortized linear (no quadratic re-copying), and
`builder_build` snapshots the accumulated text without clearing
the builder — it stays usable for further pushes.

## Contract

```json
{"schema_version":"0.1","module":{"name":"std_string_builder","version":"0.1.0","origin":"stdlib/std_string_builder.pia","package":null,"hash":"sha256:6c9d73624a000f64816824ce9e6531608ab69cd1a1593fbbd495eed285663aa1","provenance_signature":null,"trust_root":null,"allowlist":[],"policy":{"no_expose_all":false,"no_expose_all_in_release":false,"require_trusted_imports":false,"no_ambient_capabilities":false,"no_dynamic_eval":false,"extra":[]}},"module_cap_ceiling":[],"module_effects":["fail"],"module_privileges":null,"trust":[],"exposed_items":[{"kind":"function","name":"builder_build","extern":null,"type_signature":"(std_string_builder::StringBuilder) -> str","return_type":{"kind":"str"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"builder","type":{"kind":"named","name":"std_string_builder::StringBuilder","args":[]},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_string_builder.pia","hash":"sha256:6c9d73624a000f64816824ce9e6531608ab69cd1a1593fbbd495eed285663aa1"},{"kind":"function","name":"builder_len","extern":null,"type_signature":"(std_string_builder::StringBuilder) -> int","return_type":{"kind":"int"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"builder","type":{"kind":"named","name":"std_string_builder::StringBuilder","args":[]},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_string_builder.pia","hash":"sha256:6c9d73624a000f64816824ce9e6531608ab69cd1a1593fbbd495eed285663aa1"},{"kind":"function","name":"builder_push","extern":null,"type_signature":"(std_string_builder::StringBuilder, str) -> unit","return_type":{"kind":"unit"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"builder","type":{"kind":"named","name":"std_string_builder::StringBuilder","args":[]},"has_default":false,"default":null},{"name":"chunk","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_string_builder.pia","hash":"sha256:6c9d73624a000f64816824ce9e6531608ab69cd1a1593fbbd495eed285663aa1"},{"kind":"function","name":"new_builder","extern":null,"type_signature":"() -> std_string_builder::StringBuilder","return_type":{"kind":"named","name":"std_string_builder::StringBuilder","args":[]},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_string_builder.pia","hash":"sha256:6c9d73624a000f64816824ce9e6531608ab69cd1a1593fbbd495eed285663aa1"},{"kind":"function","name":"slice","extern":null,"type_signature":"(str, int, int) -> str","return_type":{"kind":"str"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"str"},"has_default":false,"default":null},{"name":"start","type":{"kind":"int"},"has_default":false,"default":null},{"name":"stop","type":{"kind":"int"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_string_builder.pia","hash":"sha256:6c9d73624a000f64816824ce9e6531608ab69cd1a1593fbbd495eed285663aa1"},{"kind":"opaque","name":"StringBuilder","type_signature":"StringBuilder","type_params":[],"type_param_constraints":[],"linear":false,"derive":[],"fields":[],"constructors":[],"origin":"stdlib/std_string_builder.pia","hash":"sha256:6c9d73624a000f64816824ce9e6531608ab69cd1a1593fbbd495eed285663aa1"}],"dependencies":["std_string_builder::StringBuilder"],"expose_list":["StringBuilder","new_builder","builder_push","builder_build","builder_len","slice"],"confirm":[]}
```
