# std_result

Checked Pia contract for `stdlib/std_result.pia`.

## err

```pia
(result[T, E]) -> option[E]
```

Project to option[E]: Some on Err, None on Ok.

## expect

```pia
(result[T, E], str) -> T
```

The Ok value; panics with message when Err.

## flatten

```pia
(result[result[T, E], E]) -> result[T, E]
```

Collapse result[result[T, E], E] into result[T, E].

## is_err

```pia
(result[T, E]) -> bool
```

True when the result is Err.

## is_ok

```pia
(result[T, E]) -> bool
```

True when the result is Ok.

## map

```pia
((T) -> U, result[T, E]) -> result[U, E]
```

Apply transform to the Ok value, if any.

## map_err

```pia
((E) -> U, result[T, E]) -> result[T, U]
```

Apply transform to the Err value, if any.

## ok

```pia
(result[T, E]) -> option[T]
```

Project to option[T]: Some on Ok, None on Err.

## recover_or

```pia
(result[T, E], T) -> T
```

The Ok value, or fallback when Err.

## unwrap_or

```pia
(result[T, E], T) -> T
```

The Ok value, or default when Err.

## Contract

```json
{"schema_version":"0.1","module":{"name":"std_result","version":"0.1.0","origin":"stdlib/std_result.pia","package":null,"hash":"sha256:eac0e65641cca431e8d462107f5b3662bb3755ce97c562548d338af35c81ed39","provenance_signature":null,"trust_root":null,"allowlist":[],"policy":{"no_expose_all":false,"no_expose_all_in_release":false,"require_trusted_imports":false,"no_ambient_capabilities":false,"no_dynamic_eval":false,"extra":[]}},"module_cap_ceiling":[],"module_effects":["fail"],"module_privileges":null,"trust":[],"exposed_items":[{"kind":"function","name":"err","extern":null,"type_signature":"(result[T, E]) -> option[E]","return_type":{"kind":"option","element":{"kind":"var","name":"E"}},"type_params":["T","E"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"result","ok":{"kind":"var","name":"T"},"error":{"kind":"var","name":"E"}},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_result.pia","hash":"sha256:eac0e65641cca431e8d462107f5b3662bb3755ce97c562548d338af35c81ed39"},{"kind":"function","name":"expect","extern":null,"type_signature":"(result[T, E], str) -> T","return_type":{"kind":"var","name":"T"},"type_params":["T","E"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"result","ok":{"kind":"var","name":"T"},"error":{"kind":"var","name":"E"}},"has_default":false,"default":null},{"name":"message","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":["fail"],"caller_required_effect":["fail"],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_result.pia","hash":"sha256:eac0e65641cca431e8d462107f5b3662bb3755ce97c562548d338af35c81ed39"},{"kind":"function","name":"flatten","extern":null,"type_signature":"(result[result[T, E], E]) -> result[T, E]","return_type":{"kind":"result","ok":{"kind":"var","name":"T"},"error":{"kind":"var","name":"E"}},"type_params":["T","E"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"result","ok":{"kind":"result","ok":{"kind":"var","name":"T"},"error":{"kind":"var","name":"E"}},"error":{"kind":"var","name":"E"}},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_result.pia","hash":"sha256:eac0e65641cca431e8d462107f5b3662bb3755ce97c562548d338af35c81ed39"},{"kind":"function","name":"is_err","extern":null,"type_signature":"(result[T, E]) -> bool","return_type":{"kind":"bool"},"type_params":["T","E"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"result","ok":{"kind":"var","name":"T"},"error":{"kind":"var","name":"E"}},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_result.pia","hash":"sha256:eac0e65641cca431e8d462107f5b3662bb3755ce97c562548d338af35c81ed39"},{"kind":"function","name":"is_ok","extern":null,"type_signature":"(result[T, E]) -> bool","return_type":{"kind":"bool"},"type_params":["T","E"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"result","ok":{"kind":"var","name":"T"},"error":{"kind":"var","name":"E"}},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_result.pia","hash":"sha256:eac0e65641cca431e8d462107f5b3662bb3755ce97c562548d338af35c81ed39"},{"kind":"function","name":"map","extern":null,"type_signature":"((T) -> U, result[T, E]) -> result[U, E]","return_type":{"kind":"result","ok":{"kind":"var","name":"U"},"error":{"kind":"var","name":"E"}},"type_params":["T","U","E"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"transform","type":{"kind":"fun","params":[{"kind":"var","name":"T"}],"return":{"kind":"var","name":"U"}},"has_default":false,"default":null},{"name":"value","type":{"kind":"result","ok":{"kind":"var","name":"T"},"error":{"kind":"var","name":"E"}},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_result.pia","hash":"sha256:eac0e65641cca431e8d462107f5b3662bb3755ce97c562548d338af35c81ed39"},{"kind":"function","name":"map_err","extern":null,"type_signature":"((E) -> U, result[T, E]) -> result[T, U]","return_type":{"kind":"result","ok":{"kind":"var","name":"T"},"error":{"kind":"var","name":"U"}},"type_params":["T","E","U"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"transform","type":{"kind":"fun","params":[{"kind":"var","name":"E"}],"return":{"kind":"var","name":"U"}},"has_default":false,"default":null},{"name":"value","type":{"kind":"result","ok":{"kind":"var","name":"T"},"error":{"kind":"var","name":"E"}},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_result.pia","hash":"sha256:eac0e65641cca431e8d462107f5b3662bb3755ce97c562548d338af35c81ed39"},{"kind":"function","name":"ok","extern":null,"type_signature":"(result[T, E]) -> option[T]","return_type":{"kind":"option","element":{"kind":"var","name":"T"}},"type_params":["T","E"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"result","ok":{"kind":"var","name":"T"},"error":{"kind":"var","name":"E"}},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_result.pia","hash":"sha256:eac0e65641cca431e8d462107f5b3662bb3755ce97c562548d338af35c81ed39"},{"kind":"function","name":"recover_or","extern":null,"type_signature":"(result[T, E], T) -> T","return_type":{"kind":"var","name":"T"},"type_params":["T","E"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"result","ok":{"kind":"var","name":"T"},"error":{"kind":"var","name":"E"}},"has_default":false,"default":null},{"name":"fallback","type":{"kind":"var","name":"T"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_result.pia","hash":"sha256:eac0e65641cca431e8d462107f5b3662bb3755ce97c562548d338af35c81ed39"},{"kind":"function","name":"unwrap_or","extern":null,"type_signature":"(result[T, E], T) -> T","return_type":{"kind":"var","name":"T"},"type_params":["T","E"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"result","ok":{"kind":"var","name":"T"},"error":{"kind":"var","name":"E"}},"has_default":false,"default":null},{"name":"default","type":{"kind":"var","name":"T"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_result.pia","hash":"sha256:eac0e65641cca431e8d462107f5b3662bb3755ce97c562548d338af35c81ed39"}],"dependencies":[],"expose_list":["is_ok","is_err","unwrap_or","map","map_err","flatten","ok","err","expect","recover_or"],"confirm":[]}
```
