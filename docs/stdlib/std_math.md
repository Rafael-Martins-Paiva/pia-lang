# std_math

Checked Pia contract for `stdlib/std_math.pia`.

## abs

```pia
(int) -> int
```

Absolute value (note: abs of the minimum int64 overflows the checked runtime).

## clamp

```pia
(int, int, int) -> int
```

Clamp value into [lower, upper] (max(lower, min(value, upper))).

## factorial

```pia
(int) -> int
```

value! ; panics when value is negative.

## gcd

```pia
(int, int) -> int
```

Greatest common divisor of left and right (non-negative result).

## is_even

```pia
(int) -> bool
```

True when value is divisible by 2.

## is_odd

```pia
(int) -> bool
```

True when value is not divisible by 2.

## max

```pia
(int, int) -> int
```

The larger of left and right.

## min

```pia
(int, int) -> int
```

The smaller of left and right.

## pow

```pia
(int, int) -> int
```

base raised to exponent; panics when exponent is negative.

## sign

```pia
(int) -> int
```

-1, 0, or 1 for negative, zero, positive.

## sum_squares

```pia
(list[int]) -> int
```

Sum of squares of the items.

## Contract

```json
{"schema_version":"0.1","module":{"name":"std_math","version":"0.1.0","origin":"stdlib/std_math.pia","package":null,"hash":"sha256:ebb4f9a5b3eb5ed87a9841b208d047baea95e0725800dd68a834672dd10bbca4","provenance_signature":null,"trust_root":null,"allowlist":[],"policy":{"no_expose_all":false,"no_expose_all_in_release":false,"require_trusted_imports":false,"no_ambient_capabilities":false,"no_dynamic_eval":false,"extra":[]}},"module_cap_ceiling":[],"module_effects":["fail"],"module_privileges":null,"trust":[],"exposed_items":[{"kind":"function","name":"abs","extern":null,"type_signature":"(int) -> int","return_type":{"kind":"int"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"int"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_math.pia","hash":"sha256:ebb4f9a5b3eb5ed87a9841b208d047baea95e0725800dd68a834672dd10bbca4"},{"kind":"function","name":"clamp","extern":null,"type_signature":"(int, int, int) -> int","return_type":{"kind":"int"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"int"},"has_default":false,"default":null},{"name":"lower","type":{"kind":"int"},"has_default":false,"default":null},{"name":"upper","type":{"kind":"int"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_math.pia","hash":"sha256:ebb4f9a5b3eb5ed87a9841b208d047baea95e0725800dd68a834672dd10bbca4"},{"kind":"function","name":"factorial","extern":null,"type_signature":"(int) -> int","return_type":{"kind":"int"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"int"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":["fail"],"caller_required_effect":["fail"],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_math.pia","hash":"sha256:ebb4f9a5b3eb5ed87a9841b208d047baea95e0725800dd68a834672dd10bbca4"},{"kind":"function","name":"gcd","extern":null,"type_signature":"(int, int) -> int","return_type":{"kind":"int"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"left","type":{"kind":"int"},"has_default":false,"default":null},{"name":"right","type":{"kind":"int"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_math.pia","hash":"sha256:ebb4f9a5b3eb5ed87a9841b208d047baea95e0725800dd68a834672dd10bbca4"},{"kind":"function","name":"is_even","extern":null,"type_signature":"(int) -> bool","return_type":{"kind":"bool"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"int"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_math.pia","hash":"sha256:ebb4f9a5b3eb5ed87a9841b208d047baea95e0725800dd68a834672dd10bbca4"},{"kind":"function","name":"is_odd","extern":null,"type_signature":"(int) -> bool","return_type":{"kind":"bool"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"int"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_math.pia","hash":"sha256:ebb4f9a5b3eb5ed87a9841b208d047baea95e0725800dd68a834672dd10bbca4"},{"kind":"function","name":"max","extern":null,"type_signature":"(int, int) -> int","return_type":{"kind":"int"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"left","type":{"kind":"int"},"has_default":false,"default":null},{"name":"right","type":{"kind":"int"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_math.pia","hash":"sha256:ebb4f9a5b3eb5ed87a9841b208d047baea95e0725800dd68a834672dd10bbca4"},{"kind":"function","name":"min","extern":null,"type_signature":"(int, int) -> int","return_type":{"kind":"int"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"left","type":{"kind":"int"},"has_default":false,"default":null},{"name":"right","type":{"kind":"int"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_math.pia","hash":"sha256:ebb4f9a5b3eb5ed87a9841b208d047baea95e0725800dd68a834672dd10bbca4"},{"kind":"function","name":"pow","extern":null,"type_signature":"(int, int) -> int","return_type":{"kind":"int"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"base","type":{"kind":"int"},"has_default":false,"default":null},{"name":"exponent","type":{"kind":"int"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":["fail"],"caller_required_effect":["fail"],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_math.pia","hash":"sha256:ebb4f9a5b3eb5ed87a9841b208d047baea95e0725800dd68a834672dd10bbca4"},{"kind":"function","name":"sign","extern":null,"type_signature":"(int) -> int","return_type":{"kind":"int"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"int"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_math.pia","hash":"sha256:ebb4f9a5b3eb5ed87a9841b208d047baea95e0725800dd68a834672dd10bbca4"},{"kind":"function","name":"sum_squares","extern":null,"type_signature":"(list[int]) -> int","return_type":{"kind":"int"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"items","type":{"kind":"list","element":{"kind":"int"}},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_math.pia","hash":"sha256:ebb4f9a5b3eb5ed87a9841b208d047baea95e0725800dd68a834672dd10bbca4"}],"dependencies":[],"expose_list":["abs","min","max","clamp","sign","pow","factorial","gcd","is_even","is_odd","sum_squares"],"confirm":[]}
```
