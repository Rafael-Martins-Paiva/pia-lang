# std_html

Checked Pia contract for `stdlib/std_html.pia`.

## escape_html

```pia
(str) -> SafeHtml
```

Escape text for an HTML body context, producing SafeHtml.

## Contract

```json
{"schema_version":"0.1","module":{"name":"std_html","version":"0.1.0","origin":"stdlib/std_html.pia","package":null,"hash":"sha256:167b99547b547e30dad895ed2bfc369053459e462b1f4e6338519c5374c2a35f","provenance_signature":null,"trust_root":null,"allowlist":[],"policy":{"no_expose_all":false,"no_expose_all_in_release":false,"require_trusted_imports":false,"no_ambient_capabilities":false,"no_dynamic_eval":false,"extra":[]}},"module_cap_ceiling":[],"module_effects":[],"module_privileges":null,"trust":[],"exposed_items":[{"kind":"function","name":"escape_html","extern":null,"type_signature":"(str) -> SafeHtml","return_type":{"kind":"named","name":"SafeHtml","args":[]},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"text","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":[],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_html.pia","hash":"sha256:167b99547b547e30dad895ed2bfc369053459e462b1f4e6338519c5374c2a35f"}],"dependencies":[],"expose_list":["escape_html"],"confirm":[]}
```
