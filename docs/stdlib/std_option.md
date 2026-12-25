# std_option

Checked Pia contract for `stdlib/std_option.pia`.

## expect

```pia
(option[T], str) -> T
```

The contained value; panics with message when None.

## filter

```pia
((T) -> bool, option[T]) -> option[T]
```

Keep the value only when it satisfies predicate.

## flatten

```pia
(option[option[T]]) -> option[T]
```

Collapse option[option[T]] into option[T].

## is_none

```pia
(option[T]) -> bool
```

True when the option is None.

## is_some

```pia
(option[T]) -> bool
```

True when the option holds a value.

## map

```pia
((T) -> U, option[T]) -> option[U]
```

Apply transform to the contained value, if any.

## ok_or

```pia
(option[T], E) -> result[T, E]
```

Some(v) -> Ok(v); None -> Err(error).

## or_else

```pia
(option[T], option[T]) -> option[T]
```

The value when Some, otherwise the fallback option.

## unwrap_or

```pia
(option[T], T) -> T
```

The contained value, or default when None.

## Contract

```json
{"schema_version":"0.1","module":{"name":"std_option","version":"0.1.0","origin":"stdlib/std_option.pia","package":null,"hash":"sha256:0da4638cb6dea08b6120ea7663a87028fa0a3645404004ff9ffe0ee78922acc1","provenance_signature":null,"trust_root":null,"allowlist":[],"policy":{"no_expose_all":false,"no_expose_all_in_release":false,"require_trusted_imports":false,"no_ambient_capabilities":false,"no_dynamic_eval":false,"extra":[]}},"module_cap_ceiling":[],"module_effects":["fail"],"module_privileges":null,"trust":[],"exposed_items":[{"kind":"function","name":"expect","extern":null,"type_signature":"(option[T], str) -> T","return_type":{"kind":"var","name":"T"},"type_params":["T"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"option","element":{"kind":"var","name":"T"}},"has_default":false,"default":null},{"name":"message","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":["fail"],"caller_required_effect":["fail"],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_option.pia","hash":"sha256:0da4638cb6dea08b6120ea7663a87028fa0a3645404004ff9ffe0ee78922acc1"},{"kind":"function","name":"filter","extern":null,"type_signature":"((T) -> bool, option[T]) -> option[T]","return_type":{"kind":"option","element":{"kind":"var","name":"T"}},"type_params":["T"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"predicate","type":{"kind":"fun","params":[{"kind":"var","name":"T"}],"return":{"kind":"bool"}},"has_default":false,"default":null},{"name":"value","type":{"kind":"option","element":{"kind":"var","name":"T"}},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_option.pia","hash":"sha256:0da4638cb6dea08b6120ea7663a87028fa0a3645404004ff9ffe0ee78922acc1"},{"kind":"function","name":"flatten","extern":null,"type_signature":"(option[option[T]]) -> option[T]","return_type":{"kind":"option","element":{"kind":"var","name":"T"}},"type_params":["T"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"option","element":{"kind":"option","element":{"kind":"var","name":"T"}}},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_option.pia","hash":"sha256:0da4638cb6dea08b6120ea7663a87028fa0a3645404004ff9ffe0ee78922acc1"},{"kind":"function","name":"is_none","extern":null,"type_signature":"(option[T]) -> bool","return_type":{"kind":"bool"},"type_params":["T"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"option","element":{"kind":"var","name":"T"}},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_option.pia","hash":"sha256:0da4638cb6dea08b6120ea7663a87028fa0a3645404004ff9ffe0ee78922acc1"},{"kind":"function","name":"is_some","extern":null,"type_signature":"(option[T]) -> bool","return_type":{"kind":"bool"},"type_params":["T"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"option","element":{"kind":"var","name":"T"}},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_option.pia","hash":"sha256:0da4638cb6dea08b6120ea7663a87028fa0a3645404004ff9ffe0ee78922acc1"},{"kind":"function","name":"map","extern":null,"type_signature":"((T) -> U, option[T]) -> option[U]","return_type":{"kind":"option","element":{"kind":"var","name":"U"}},"type_params":["T","U"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"transform","type":{"kind":"fun","params":[{"kind":"var","name":"T"}],"return":{"kind":"var","name":"U"}},"has_default":false,"default":null},{"name":"value","type":{"kind":"option","element":{"kind":"var","name":"T"}},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_option.pia","hash":"sha256:0da4638cb6dea08b6120ea7663a87028fa0a3645404004ff9ffe0ee78922acc1"},{"kind":"function","name":"ok_or","extern":null,"type_signature":"(option[T], E) -> result[T, E]","return_type":{"kind":"result","ok":{"kind":"var","name":"T"},"error":{"kind":"var","name":"E"}},"type_params":["T","E"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"option","element":{"kind":"var","name":"T"}},"has_default":false,"default":null},{"name":"error","type":{"kind":"var","name":"E"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_option.pia","hash":"sha256:0da4638cb6dea08b6120ea7663a87028fa0a3645404004ff9ffe0ee78922acc1"},{"kind":"function","name":"or_else","extern":null,"type_signature":"(option[T], option[T]) -> option[T]","return_type":{"kind":"option","element":{"kind":"var","name":"T"}},"type_params":["T"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"option","element":{"kind":"var","name":"T"}},"has_default":false,"default":null},{"name":"fallback","type":{"kind":"option","element":{"kind":"var","name":"T"}},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_option.pia","hash":"sha256:0da4638cb6dea08b6120ea7663a87028fa0a3645404004ff9ffe0ee78922acc1"},{"kind":"function","name":"unwrap_or","extern":null,"type_signature":"(option[T], T) -> T","return_type":{"kind":"var","name":"T"},"type_params":["T"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"option","element":{"kind":"var","name":"T"}},"has_default":false,"default":null},{"name":"default","type":{"kind":"var","name":"T"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_option.pia","hash":"sha256:0da4638cb6dea08b6120ea7663a87028fa0a3645404004ff9ffe0ee78922acc1"}],"dependencies":[],"expose_list":["is_some","is_none","unwrap_or","map","filter","flatten","or_else","expect","ok_or"],"confirm":[]}
```
