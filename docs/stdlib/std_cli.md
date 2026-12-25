# std_cli

Checked Pia contract for `stdlib/std_cli.pia`.

## flag_value

```pia
(list[str], str) -> option[str]
```

Value of --name=value, --name value, or -name in argv (None when absent).

## has_flag

```pia
(list[str], str) -> bool
```

True when --name or -name appears in argv before any bare --.

## help_requested

```pia
(list[str]) -> bool
```

True when --help/-help or --h/-h appears in argv.

## positionals

```pia
(list[str]) -> list[str]
```

Non-flag tokens: everything after --, a lone -, and plain tokens (space-separated flag values included).

## Contract

```json
{"schema_version":"0.1","module":{"name":"std_cli","version":"0.1.0","origin":"stdlib/std_cli.pia","package":null,"hash":"sha256:ad096e853c02f6811c5c874aa7879d6e7a13f774a7d9f2f1d360968b7dcb2d5b","provenance_signature":null,"trust_root":null,"allowlist":[],"policy":{"no_expose_all":false,"no_expose_all_in_release":false,"require_trusted_imports":false,"no_ambient_capabilities":false,"no_dynamic_eval":false,"extra":[]}},"module_cap_ceiling":[],"module_effects":["fail"],"module_privileges":null,"trust":[],"exposed_items":[{"kind":"function","name":"flag_value","extern":null,"type_signature":"(list[str], str) -> option[str]","return_type":{"kind":"option","element":{"kind":"str"}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"args","type":{"kind":"list","element":{"kind":"str"}},"has_default":false,"default":null},{"name":"name","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_cli.pia","hash":"sha256:ad096e853c02f6811c5c874aa7879d6e7a13f774a7d9f2f1d360968b7dcb2d5b"},{"kind":"function","name":"has_flag","extern":null,"type_signature":"(list[str], str) -> bool","return_type":{"kind":"bool"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"args","type":{"kind":"list","element":{"kind":"str"}},"has_default":false,"default":null},{"name":"name","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_cli.pia","hash":"sha256:ad096e853c02f6811c5c874aa7879d6e7a13f774a7d9f2f1d360968b7dcb2d5b"},{"kind":"function","name":"help_requested","extern":null,"type_signature":"(list[str]) -> bool","return_type":{"kind":"bool"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"args","type":{"kind":"list","element":{"kind":"str"}},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_cli.pia","hash":"sha256:ad096e853c02f6811c5c874aa7879d6e7a13f774a7d9f2f1d360968b7dcb2d5b"},{"kind":"function","name":"positionals","extern":null,"type_signature":"(list[str]) -> list[str]","return_type":{"kind":"list","element":{"kind":"str"}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"args","type":{"kind":"list","element":{"kind":"str"}},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_cli.pia","hash":"sha256:ad096e853c02f6811c5c874aa7879d6e7a13f774a7d9f2f1d360968b7dcb2d5b"}],"dependencies":[],"expose_list":["flag_value","has_flag","positionals","help_requested"],"confirm":[]}
```
