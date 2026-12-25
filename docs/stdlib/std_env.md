# std_env

Checked Pia contract for `stdlib/std_env.pia`.

## get_env

```pia
(str) -> option[str]
```

Look up an environment variable; None when unset.

## get_secret

```pia
(str) -> option[Secret[str]]
```

get_env labeled Secret[str] for credential-style values.

## Contract

```json
{"schema_version":"0.1","module":{"name":"std_env","version":"0.1.0","origin":"stdlib/std_env.pia","package":null,"hash":"sha256:dec3167a85c9645c65499c66191e71b896d5bb57c01dbbfb38ae421f64acc5cf","provenance_signature":null,"trust_root":null,"allowlist":[],"policy":{"no_expose_all":false,"no_expose_all_in_release":false,"require_trusted_imports":false,"no_ambient_capabilities":false,"no_dynamic_eval":false,"extra":[]}},"module_cap_ceiling":["env"],"module_effects":["env"],"module_privileges":[{"name":"env.read","params":[]}],"trust":[],"exposed_items":[{"kind":"function","name":"get_env","extern":null,"type_signature":"(str) -> option[str]","return_type":{"kind":"option","element":{"kind":"str"}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"name","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":["env"],"caller_required_cap":["env"],"module_cap_ceiling":["env"],"effects":["env"],"caller_required_effect":["env"],"effect_module_ceiling":["env"],"privileges":[{"name":"env.read","params":[]}],"caller_required_privileges":[{"name":"env.read","params":[]}],"module_privilege_ceiling":[{"name":"env.read","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_env.pia","hash":"sha256:dec3167a85c9645c65499c66191e71b896d5bb57c01dbbfb38ae421f64acc5cf"},{"kind":"function","name":"get_secret","extern":null,"type_signature":"(str) -> option[Secret[str]]","return_type":{"kind":"option","element":{"kind":"named","name":"Secret","args":[{"kind":"str"}]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"name","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":["env"],"caller_required_cap":["env"],"module_cap_ceiling":["env"],"effects":["env"],"caller_required_effect":["env"],"effect_module_ceiling":["env"],"privileges":[{"name":"env.read","params":[]}],"caller_required_privileges":[{"name":"env.read","params":[]}],"module_privilege_ceiling":[{"name":"env.read","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_env.pia","hash":"sha256:dec3167a85c9645c65499c66191e71b896d5bb57c01dbbfb38ae421f64acc5cf"}],"dependencies":[],"expose_list":["get_env","get_secret"],"confirm":[]}
```
