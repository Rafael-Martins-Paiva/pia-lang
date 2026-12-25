# std_io

Checked Pia contract for `stdlib/std_io.pia`.

## eprint

```pia
(T) -> unit
```

Write a value to stderr, with the same sink rules as print.

## print

```pia
(T) -> unit
```

Write a value to stdout (secret-labeled values are rejected by the checker).

## print_html

```pia
(SafeHtml) -> unit
```

Write escaped HTML (SafeHtml from std_html) to stdout.

## read_all

```pia
() -> str
```

Read stdin to EOF (64 MiB cap, same as file reads).

## read_line

```pia
() -> option[str]
```

Read one stdin line without its newline; None at EOF.

## read_line_untrusted

```pia
() -> option[Untrusted[str]]
```

read_line labeled Untrusted[str] for tainted input handling.

## secure_log

```pia
(str) -> unit
```

Log a plain string to the audit sink accepted for confidential data.

## Contract

```json
{"schema_version":"0.1","module":{"name":"std_io","version":"0.1.0","origin":"stdlib/std_io.pia","package":null,"hash":"sha256:f3b2bb15c9759673ed0f1e2028dd8b1b7825b5a4d3c779a4b34284ef26079037","provenance_signature":null,"trust_root":null,"allowlist":[],"policy":{"no_expose_all":false,"no_expose_all_in_release":false,"require_trusted_imports":false,"no_ambient_capabilities":false,"no_dynamic_eval":false,"extra":[]}},"module_cap_ceiling":["stdio"],"module_effects":["stdio"],"module_privileges":[{"name":"stdio.print","params":[]},{"name":"stdio.read","params":[]}],"trust":[],"exposed_items":[{"kind":"function","name":"eprint","extern":null,"type_signature":"(T) -> unit","return_type":{"kind":"unit"},"type_params":["T"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"var","name":"T"},"has_default":false,"default":null}],"required_cap":["stdio"],"caller_required_cap":["stdio"],"module_cap_ceiling":["stdio"],"effects":["stdio"],"caller_required_effect":["stdio"],"effect_module_ceiling":["stdio"],"privileges":[{"name":"stdio.print","params":[]}],"caller_required_privileges":[{"name":"stdio.print","params":[]}],"module_privilege_ceiling":[{"name":"stdio.print","params":[]},{"name":"stdio.read","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_io.pia","hash":"sha256:f3b2bb15c9759673ed0f1e2028dd8b1b7825b5a4d3c779a4b34284ef26079037"},{"kind":"function","name":"print","extern":null,"type_signature":"(T) -> unit","return_type":{"kind":"unit"},"type_params":["T"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"var","name":"T"},"has_default":false,"default":null}],"required_cap":["stdio"],"caller_required_cap":["stdio"],"module_cap_ceiling":["stdio"],"effects":["stdio"],"caller_required_effect":["stdio"],"effect_module_ceiling":["stdio"],"privileges":[{"name":"stdio.print","params":[]}],"caller_required_privileges":[{"name":"stdio.print","params":[]}],"module_privilege_ceiling":[{"name":"stdio.print","params":[]},{"name":"stdio.read","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_io.pia","hash":"sha256:f3b2bb15c9759673ed0f1e2028dd8b1b7825b5a4d3c779a4b34284ef26079037"},{"kind":"function","name":"print_html","extern":null,"type_signature":"(SafeHtml) -> unit","return_type":{"kind":"unit"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"named","name":"SafeHtml","args":[]},"has_default":false,"default":null}],"required_cap":["stdio"],"caller_required_cap":["stdio"],"module_cap_ceiling":["stdio"],"effects":["stdio"],"caller_required_effect":["stdio"],"effect_module_ceiling":["stdio"],"privileges":[{"name":"stdio.print","params":[]}],"caller_required_privileges":[{"name":"stdio.print","params":[]}],"module_privilege_ceiling":[{"name":"stdio.print","params":[]},{"name":"stdio.read","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_io.pia","hash":"sha256:f3b2bb15c9759673ed0f1e2028dd8b1b7825b5a4d3c779a4b34284ef26079037"},{"kind":"function","name":"read_all","extern":null,"type_signature":"() -> str","return_type":{"kind":"str"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[],"required_cap":["stdio"],"caller_required_cap":["stdio"],"module_cap_ceiling":["stdio"],"effects":["stdio"],"caller_required_effect":["stdio"],"effect_module_ceiling":["stdio"],"privileges":[{"name":"stdio.read","params":[]}],"caller_required_privileges":[{"name":"stdio.read","params":[]}],"module_privilege_ceiling":[{"name":"stdio.print","params":[]},{"name":"stdio.read","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_io.pia","hash":"sha256:f3b2bb15c9759673ed0f1e2028dd8b1b7825b5a4d3c779a4b34284ef26079037"},{"kind":"function","name":"read_line","extern":null,"type_signature":"() -> option[str]","return_type":{"kind":"option","element":{"kind":"str"}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[],"required_cap":["stdio"],"caller_required_cap":["stdio"],"module_cap_ceiling":["stdio"],"effects":["stdio"],"caller_required_effect":["stdio"],"effect_module_ceiling":["stdio"],"privileges":[{"name":"stdio.read","params":[]}],"caller_required_privileges":[{"name":"stdio.read","params":[]}],"module_privilege_ceiling":[{"name":"stdio.print","params":[]},{"name":"stdio.read","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_io.pia","hash":"sha256:f3b2bb15c9759673ed0f1e2028dd8b1b7825b5a4d3c779a4b34284ef26079037"},{"kind":"function","name":"read_line_untrusted","extern":null,"type_signature":"() -> option[Untrusted[str]]","return_type":{"kind":"option","element":{"kind":"named","name":"Untrusted","args":[{"kind":"str"}]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[],"required_cap":["stdio"],"caller_required_cap":["stdio"],"module_cap_ceiling":["stdio"],"effects":["stdio"],"caller_required_effect":["stdio"],"effect_module_ceiling":["stdio"],"privileges":[{"name":"stdio.read","params":[]}],"caller_required_privileges":[{"name":"stdio.read","params":[]}],"module_privilege_ceiling":[{"name":"stdio.print","params":[]},{"name":"stdio.read","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_io.pia","hash":"sha256:f3b2bb15c9759673ed0f1e2028dd8b1b7825b5a4d3c779a4b34284ef26079037"},{"kind":"function","name":"secure_log","extern":null,"type_signature":"(str) -> unit","return_type":{"kind":"unit"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":["stdio"],"caller_required_cap":["stdio"],"module_cap_ceiling":["stdio"],"effects":["stdio"],"caller_required_effect":["stdio"],"effect_module_ceiling":["stdio"],"privileges":[{"name":"stdio.print","params":[]}],"caller_required_privileges":[{"name":"stdio.print","params":[]}],"module_privilege_ceiling":[{"name":"stdio.print","params":[]},{"name":"stdio.read","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_io.pia","hash":"sha256:f3b2bb15c9759673ed0f1e2028dd8b1b7825b5a4d3c779a4b34284ef26079037"}],"dependencies":[],"expose_list":["print","secure_log","eprint","read_line","read_line_untrusted","read_all","print_html"],"confirm":[]}
```
