# std_security

Checked Pia contract for `stdlib/std_security.pia`.

## has_grant

```pia
(str, str) -> bool
```

Dynamic grant check for runtime-only values (decoded config,
network input): the host process configures grants through
the PIA_GRANTS environment variable (comma-separated
verb:scope entries, "*" scope or trailing-"*" prefix match).
Default deny when unset.
True when the verb/scope pair has been granted (runtime capability check data).

## open_for_tenant

```pia
(Scoped[Tenant, str], Tenant) -> str
```

Compile-time tenant pairing sink: the tenant argument must
unify with the Scoped type's tenant parameter, so a value
labeled for one literal tenant cannot be opened with another.
Plain (non-literal) TenantId values do not unify with literal
singleton types and are rejected here; use tenant_same for
runtime comparison of dynamic tenant ids.
Unwrap a Scoped value when the tenant matches (compile-time pairing sink).

## secret

```pia
(T) -> Secret[T]
```

Label a value Secret[T]: the checker forbids it reaching public sinks (print).

## tenant_id

```pia
(str) -> TenantId
```

Mint an opaque TenantId from a name (only this module can mint).

## tenant_same

```pia
(TenantId, TenantId) -> bool
```

True when both TenantIds denote the same tenant.

## tenant_scoped

```pia
(T) -> TenantScoped[T]
```

Label a value TenantScoped[T] (single-label tenant scoping).

## tenant_scoped_for

```pia
(Tenant, T) -> Scoped[Tenant, T]
```

Scoped[Tenant, T] carries the tenant's type in the label:
Label a value Scoped[Tenant, T] for a specific tenant id value.

## trusted

```pia
(T) -> Trusted[T]
```

Label a value Trusted[T] (vouched by a trusted source).

## untrusted

```pia
(T) -> Untrusted[T]
```

Label a value Untrusted[T] (attacker-controlled input).

## Contract

```json
{"schema_version":"0.1","module":{"name":"std_security","version":"0.1.0","origin":"stdlib/std_security.pia","package":null,"hash":"sha256:97167820b6c5838091ae36a3230410605e93e10e7f3ec947358fa87da45e7744","provenance_signature":null,"trust_root":null,"allowlist":[],"policy":{"no_expose_all":false,"no_expose_all_in_release":false,"require_trusted_imports":false,"no_ambient_capabilities":false,"no_dynamic_eval":false,"extra":[]}},"module_cap_ceiling":[],"module_effects":[],"module_privileges":null,"trust":[],"exposed_items":[{"kind":"function","name":"has_grant","extern":null,"type_signature":"(str, str) -> bool","return_type":{"kind":"bool"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"verb","type":{"kind":"str"},"has_default":false,"default":null},{"name":"scope","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":[],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_security.pia","hash":"sha256:97167820b6c5838091ae36a3230410605e93e10e7f3ec947358fa87da45e7744"},{"kind":"function","name":"open_for_tenant","extern":null,"type_signature":"(Scoped[Tenant, str], Tenant) -> str","return_type":{"kind":"str"},"type_params":["Tenant"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"named","name":"Scoped","args":[{"kind":"var","name":"Tenant"},{"kind":"str"}]},"has_default":false,"default":null},{"name":"tenant","type":{"kind":"var","name":"Tenant"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":[],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_security.pia","hash":"sha256:97167820b6c5838091ae36a3230410605e93e10e7f3ec947358fa87da45e7744"},{"kind":"function","name":"secret","extern":null,"type_signature":"(T) -> Secret[T]","return_type":{"kind":"named","name":"Secret","args":[{"kind":"var","name":"T"}]},"type_params":["T"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"var","name":"T"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":[],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_security.pia","hash":"sha256:97167820b6c5838091ae36a3230410605e93e10e7f3ec947358fa87da45e7744"},{"kind":"function","name":"tenant_id","extern":null,"type_signature":"(str) -> TenantId","return_type":{"kind":"named","name":"TenantId","args":[]},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"name","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":[],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_security.pia","hash":"sha256:97167820b6c5838091ae36a3230410605e93e10e7f3ec947358fa87da45e7744"},{"kind":"function","name":"tenant_same","extern":null,"type_signature":"(TenantId, TenantId) -> bool","return_type":{"kind":"bool"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"left","type":{"kind":"named","name":"TenantId","args":[]},"has_default":false,"default":null},{"name":"right","type":{"kind":"named","name":"TenantId","args":[]},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":[],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_security.pia","hash":"sha256:97167820b6c5838091ae36a3230410605e93e10e7f3ec947358fa87da45e7744"},{"kind":"function","name":"tenant_scoped","extern":null,"type_signature":"(T) -> TenantScoped[T]","return_type":{"kind":"named","name":"TenantScoped","args":[{"kind":"var","name":"T"}]},"type_params":["T"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"var","name":"T"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":[],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_security.pia","hash":"sha256:97167820b6c5838091ae36a3230410605e93e10e7f3ec947358fa87da45e7744"},{"kind":"function","name":"tenant_scoped_for","extern":null,"type_signature":"(Tenant, T) -> Scoped[Tenant, T]","return_type":{"kind":"named","name":"Scoped","args":[{"kind":"var","name":"Tenant"},{"kind":"var","name":"T"}]},"type_params":["Tenant","T"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"tenant","type":{"kind":"var","name":"Tenant"},"has_default":false,"default":null},{"name":"value","type":{"kind":"var","name":"T"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":[],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_security.pia","hash":"sha256:97167820b6c5838091ae36a3230410605e93e10e7f3ec947358fa87da45e7744"},{"kind":"function","name":"trusted","extern":null,"type_signature":"(T) -> Trusted[T]","return_type":{"kind":"named","name":"Trusted","args":[{"kind":"var","name":"T"}]},"type_params":["T"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"var","name":"T"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":[],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_security.pia","hash":"sha256:97167820b6c5838091ae36a3230410605e93e10e7f3ec947358fa87da45e7744"},{"kind":"function","name":"untrusted","extern":null,"type_signature":"(T) -> Untrusted[T]","return_type":{"kind":"named","name":"Untrusted","args":[{"kind":"var","name":"T"}]},"type_params":["T"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"var","name":"T"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":[],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_security.pia","hash":"sha256:97167820b6c5838091ae36a3230410605e93e10e7f3ec947358fa87da45e7744"}],"dependencies":[],"expose_list":["secret","untrusted","tenant_scoped","trusted","tenant_id","tenant_same","tenant_scoped_for","open_for_tenant","has_grant"],"confirm":[]}
```
