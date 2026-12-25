# std_set

Checked Pia contract for `stdlib/std_set.pia`.

## contains

```pia
(set[T], T) -> bool
```

True when item is in the set.

## difference

```pia
(set[T], set[T]) -> set[T]
```

Items of left that are not in right, in left's order.

## empty

```pia
() -> set[T]
```

The empty set.

## from_list

```pia
(list[T]) -> set[T]
```

Set of the list's items (duplicates dropped, first occurrence wins).

## insert

```pia
(set[T], T) -> set[T]
```

Set with item added (unchanged when already present).

## intersect

```pia
(set[T], set[T]) -> set[T]
```

Items present in both sets, in left's order.

## is_empty

```pia
(set[T]) -> bool
```

True when the set has no elements.

## is_subset

```pia
(set[T], set[T]) -> bool
```

True when every item of left is in right.

## remove

```pia
(set[T], T) -> set[T]
```

Set without item (unchanged when absent).

## size

```pia
(set[T]) -> int
```

Number of elements.

## to_list

```pia
(set[T]) -> list[T]
```

Items as a list, in insertion order.

## union

```pia
(set[T], set[T]) -> set[T]
```

All items of left and right (left order first).

## Contract

```json
{"schema_version":"0.1","module":{"name":"std_set","version":"0.1.0","origin":"stdlib/std_set.pia","package":null,"hash":"sha256:c18fa8c1724e86bdb40bdcdcf835e3c891d5ca3ec5cbd103bb5f294601badef1","provenance_signature":null,"trust_root":null,"allowlist":[],"policy":{"no_expose_all":false,"no_expose_all_in_release":false,"require_trusted_imports":false,"no_ambient_capabilities":false,"no_dynamic_eval":false,"extra":[]}},"module_cap_ceiling":[],"module_effects":[],"module_privileges":null,"trust":[],"exposed_items":[{"kind":"function","name":"contains","extern":null,"type_signature":"(set[T], T) -> bool","return_type":{"kind":"bool"},"type_params":["T"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[{"name":"T","constraints":["Eq"]}],"params":[{"name":"value","type":{"kind":"named","name":"set","args":[{"kind":"var","name":"T"}]},"has_default":false,"default":null},{"name":"item","type":{"kind":"var","name":"T"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":[],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_set.pia","hash":"sha256:c18fa8c1724e86bdb40bdcdcf835e3c891d5ca3ec5cbd103bb5f294601badef1"},{"kind":"function","name":"difference","extern":null,"type_signature":"(set[T], set[T]) -> set[T]","return_type":{"kind":"named","name":"set","args":[{"kind":"var","name":"T"}]},"type_params":["T"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[{"name":"T","constraints":["Eq"]}],"params":[{"name":"left","type":{"kind":"named","name":"set","args":[{"kind":"var","name":"T"}]},"has_default":false,"default":null},{"name":"right","type":{"kind":"named","name":"set","args":[{"kind":"var","name":"T"}]},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":[],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_set.pia","hash":"sha256:c18fa8c1724e86bdb40bdcdcf835e3c891d5ca3ec5cbd103bb5f294601badef1"},{"kind":"function","name":"empty","extern":null,"type_signature":"() -> set[T]","return_type":{"kind":"named","name":"set","args":[{"kind":"var","name":"T"}]},"type_params":["T"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":[],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_set.pia","hash":"sha256:c18fa8c1724e86bdb40bdcdcf835e3c891d5ca3ec5cbd103bb5f294601badef1"},{"kind":"function","name":"from_list","extern":null,"type_signature":"(list[T]) -> set[T]","return_type":{"kind":"named","name":"set","args":[{"kind":"var","name":"T"}]},"type_params":["T"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[{"name":"T","constraints":["Eq"]}],"params":[{"name":"items","type":{"kind":"list","element":{"kind":"var","name":"T"}},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":[],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_set.pia","hash":"sha256:c18fa8c1724e86bdb40bdcdcf835e3c891d5ca3ec5cbd103bb5f294601badef1"},{"kind":"function","name":"insert","extern":null,"type_signature":"(set[T], T) -> set[T]","return_type":{"kind":"named","name":"set","args":[{"kind":"var","name":"T"}]},"type_params":["T"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[{"name":"T","constraints":["Eq"]}],"params":[{"name":"value","type":{"kind":"named","name":"set","args":[{"kind":"var","name":"T"}]},"has_default":false,"default":null},{"name":"item","type":{"kind":"var","name":"T"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":[],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_set.pia","hash":"sha256:c18fa8c1724e86bdb40bdcdcf835e3c891d5ca3ec5cbd103bb5f294601badef1"},{"kind":"function","name":"intersect","extern":null,"type_signature":"(set[T], set[T]) -> set[T]","return_type":{"kind":"named","name":"set","args":[{"kind":"var","name":"T"}]},"type_params":["T"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[{"name":"T","constraints":["Eq"]}],"params":[{"name":"left","type":{"kind":"named","name":"set","args":[{"kind":"var","name":"T"}]},"has_default":false,"default":null},{"name":"right","type":{"kind":"named","name":"set","args":[{"kind":"var","name":"T"}]},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":[],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_set.pia","hash":"sha256:c18fa8c1724e86bdb40bdcdcf835e3c891d5ca3ec5cbd103bb5f294601badef1"},{"kind":"function","name":"is_empty","extern":null,"type_signature":"(set[T]) -> bool","return_type":{"kind":"bool"},"type_params":["T"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"named","name":"set","args":[{"kind":"var","name":"T"}]},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":[],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_set.pia","hash":"sha256:c18fa8c1724e86bdb40bdcdcf835e3c891d5ca3ec5cbd103bb5f294601badef1"},{"kind":"function","name":"is_subset","extern":null,"type_signature":"(set[T], set[T]) -> bool","return_type":{"kind":"bool"},"type_params":["T"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[{"name":"T","constraints":["Eq"]}],"params":[{"name":"left","type":{"kind":"named","name":"set","args":[{"kind":"var","name":"T"}]},"has_default":false,"default":null},{"name":"right","type":{"kind":"named","name":"set","args":[{"kind":"var","name":"T"}]},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":[],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_set.pia","hash":"sha256:c18fa8c1724e86bdb40bdcdcf835e3c891d5ca3ec5cbd103bb5f294601badef1"},{"kind":"function","name":"remove","extern":null,"type_signature":"(set[T], T) -> set[T]","return_type":{"kind":"named","name":"set","args":[{"kind":"var","name":"T"}]},"type_params":["T"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[{"name":"T","constraints":["Eq"]}],"params":[{"name":"value","type":{"kind":"named","name":"set","args":[{"kind":"var","name":"T"}]},"has_default":false,"default":null},{"name":"item","type":{"kind":"var","name":"T"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":[],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_set.pia","hash":"sha256:c18fa8c1724e86bdb40bdcdcf835e3c891d5ca3ec5cbd103bb5f294601badef1"},{"kind":"function","name":"size","extern":null,"type_signature":"(set[T]) -> int","return_type":{"kind":"int"},"type_params":["T"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"named","name":"set","args":[{"kind":"var","name":"T"}]},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":[],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_set.pia","hash":"sha256:c18fa8c1724e86bdb40bdcdcf835e3c891d5ca3ec5cbd103bb5f294601badef1"},{"kind":"function","name":"to_list","extern":null,"type_signature":"(set[T]) -> list[T]","return_type":{"kind":"list","element":{"kind":"var","name":"T"}},"type_params":["T"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"named","name":"set","args":[{"kind":"var","name":"T"}]},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":[],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_set.pia","hash":"sha256:c18fa8c1724e86bdb40bdcdcf835e3c891d5ca3ec5cbd103bb5f294601badef1"},{"kind":"function","name":"union","extern":null,"type_signature":"(set[T], set[T]) -> set[T]","return_type":{"kind":"named","name":"set","args":[{"kind":"var","name":"T"}]},"type_params":["T"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[{"name":"T","constraints":["Eq"]}],"params":[{"name":"left","type":{"kind":"named","name":"set","args":[{"kind":"var","name":"T"}]},"has_default":false,"default":null},{"name":"right","type":{"kind":"named","name":"set","args":[{"kind":"var","name":"T"}]},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":[],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_set.pia","hash":"sha256:c18fa8c1724e86bdb40bdcdcf835e3c891d5ca3ec5cbd103bb5f294601badef1"}],"dependencies":[],"expose_list":["Set","empty","from_list","to_list","contains","insert","remove","union","intersect","difference","is_subset","size","is_empty"],"confirm":[]}
```
