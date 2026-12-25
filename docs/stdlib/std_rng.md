# std_rng

Checked Pia contract for `stdlib/std_rng.pia`.

## random_int

```pia
(int, int) -> int
```

Uniform random int in [minimum, maximum] inclusive (OS randomness).

## Contract

```json
{"schema_version":"0.1","module":{"name":"std_rng","version":"0.1.0","origin":"stdlib/std_rng.pia","package":null,"hash":"sha256:b5379d355ef2cda83418c958d7feaa584e0f079878ed1c2d35be395064c9bd14","provenance_signature":null,"trust_root":null,"allowlist":[],"policy":{"no_expose_all":false,"no_expose_all_in_release":false,"require_trusted_imports":false,"no_ambient_capabilities":false,"no_dynamic_eval":false,"extra":[]}},"module_cap_ceiling":["rng"],"module_effects":["rng"],"module_privileges":[{"name":"rng.int","params":[]}],"trust":[],"exposed_items":[{"kind":"function","name":"random_int","extern":null,"type_signature":"(int, int) -> int","return_type":{"kind":"int"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"minimum","type":{"kind":"int"},"has_default":false,"default":null},{"name":"maximum","type":{"kind":"int"},"has_default":false,"default":null}],"required_cap":["rng"],"caller_required_cap":["rng"],"module_cap_ceiling":["rng"],"effects":["rng"],"caller_required_effect":["rng"],"effect_module_ceiling":["rng"],"privileges":[{"name":"rng.int","params":[]}],"caller_required_privileges":[{"name":"rng.int","params":[]}],"module_privilege_ceiling":[{"name":"rng.int","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_rng.pia","hash":"sha256:b5379d355ef2cda83418c958d7feaa584e0f079878ed1c2d35be395064c9bd14"}],"dependencies":[],"expose_list":["random_int"],"confirm":[]}
```
