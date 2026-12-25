# std_list

Checked Pia contract for `stdlib/std_list.pia`.

## any

```pia
((T) -> bool, list[T]) -> bool
```

True when any item satisfies predicate (short-circuits).

## append

```pia
(list[T], list[T]) -> list[T]
```

Concatenation of items and extra.

## contains

```pia
(list[T], T) -> bool
```

True when value occurs in items.

## drop

```pia
(list[T], int) -> list[T]
```

Items after the first count items.

## every

```pia
((T) -> bool, list[T]) -> bool
```

True when every item satisfies predicate (short-circuits; true on empty).

## filter

```pia
((T) -> bool, list[T]) -> list[T]
```

Keep items satisfying predicate, in order.

## find

```pia
((T) -> bool, list[T]) -> option[T]
```

First item satisfying predicate, or None.

## flatten

```pia
(list[list[T]]) -> list[T]
```

Concatenate a list of lists into one list.

## is_sorted

```pia
(list[T]) -> bool
```

True when items are in non-decreasing order.

## map

```pia
((T) -> U, list[T]) -> list[U]
```

All traversals are iterative loops over an array buffer
(array_push is amortized linear, to_array/array_to_list copy
once), so neither C-stack depth nor list concatenation grows
quadratically with input size. The mergesorts recurse only
over halving splits (depth log n); merges are two-pointer
loops. `find`/`drop` are direct tail calls.
Apply transform to every item (transform first, items second).

## max_value

```pia
(list[int]) -> option[int]
```

Largest int, or None on empty.

## min_value

```pia
(list[int]) -> option[int]
```

Smallest int, or None on empty.

## product

```pia
(list[int]) -> int
```

Product of int items (1 for empty).

## range

```pia
(int, int) -> list[int]
```

[start, stop) as a list of ints (empty when stop <= start).

## reverse

```pia
(list[T]) -> list[T]
```

Items in reverse order.

## sort

```pia
(list[T]) -> list[T]
```

Ascending mergesort (stable, O(n log n)).

## sort_by

```pia
(list[T], (T) -> U) -> list[T]
```

Ascending sort by the key extracted from each item.

## sort_descending

```pia
(list[T]) -> list[T]
```

Descending mergesort.

## sum

```pia
(list[int]) -> int
```

Sum of int items (0 for empty).

## take

```pia
(list[T], int) -> list[T]
```

First count items (fewer when the list is shorter; negative counts take none).

## unique

```pia
(list[T]) -> list[T]
```

Items with duplicates removed, first occurrence wins.

## zip

```pia
(list[T], list[U]) -> list[(T, U)]
```

Pairs by position, stopping at the shorter list.

## Contract

```json
{"schema_version":"0.1","module":{"name":"std_list","version":"0.1.0","origin":"stdlib/std_list.pia","package":null,"hash":"sha256:85fd4128bc8c2166c4b893876154b00af5e129d5147421071f030f75851cf499","provenance_signature":null,"trust_root":null,"allowlist":[],"policy":{"no_expose_all":false,"no_expose_all_in_release":false,"require_trusted_imports":false,"no_ambient_capabilities":false,"no_dynamic_eval":false,"extra":[]}},"module_cap_ceiling":[],"module_effects":[],"module_privileges":null,"trust":[],"exposed_items":[{"kind":"function","name":"any","extern":null,"type_signature":"((T) -> bool, list[T]) -> bool","return_type":{"kind":"bool"},"type_params":["T"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"predicate","type":{"kind":"fun","params":[{"kind":"var","name":"T"}],"return":{"kind":"bool"}},"has_default":false,"default":null},{"name":"items","type":{"kind":"list","element":{"kind":"var","name":"T"}},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":[],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_list.pia","hash":"sha256:85fd4128bc8c2166c4b893876154b00af5e129d5147421071f030f75851cf499"},{"kind":"function","name":"append","extern":null,"type_signature":"(list[T], list[T]) -> list[T]","return_type":{"kind":"list","element":{"kind":"var","name":"T"}},"type_params":["T"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"items","type":{"kind":"list","element":{"kind":"var","name":"T"}},"has_default":false,"default":null},{"name":"extra","type":{"kind":"list","element":{"kind":"var","name":"T"}},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":[],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_list.pia","hash":"sha256:85fd4128bc8c2166c4b893876154b00af5e129d5147421071f030f75851cf499"},{"kind":"function","name":"contains","extern":null,"type_signature":"(list[T], T) -> bool","return_type":{"kind":"bool"},"type_params":["T"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"items","type":{"kind":"list","element":{"kind":"var","name":"T"}},"has_default":false,"default":null},{"name":"value","type":{"kind":"var","name":"T"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":[],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_list.pia","hash":"sha256:85fd4128bc8c2166c4b893876154b00af5e129d5147421071f030f75851cf499"},{"kind":"function","name":"drop","extern":null,"type_signature":"(list[T], int) -> list[T]","return_type":{"kind":"list","element":{"kind":"var","name":"T"}},"type_params":["T"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"items","type":{"kind":"list","element":{"kind":"var","name":"T"}},"has_default":false,"default":null},{"name":"count","type":{"kind":"int"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":[],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_list.pia","hash":"sha256:85fd4128bc8c2166c4b893876154b00af5e129d5147421071f030f75851cf499"},{"kind":"function","name":"every","extern":null,"type_signature":"((T) -> bool, list[T]) -> bool","return_type":{"kind":"bool"},"type_params":["T"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"predicate","type":{"kind":"fun","params":[{"kind":"var","name":"T"}],"return":{"kind":"bool"}},"has_default":false,"default":null},{"name":"items","type":{"kind":"list","element":{"kind":"var","name":"T"}},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":[],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_list.pia","hash":"sha256:85fd4128bc8c2166c4b893876154b00af5e129d5147421071f030f75851cf499"},{"kind":"function","name":"filter","extern":null,"type_signature":"((T) -> bool, list[T]) -> list[T]","return_type":{"kind":"list","element":{"kind":"var","name":"T"}},"type_params":["T"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"predicate","type":{"kind":"fun","params":[{"kind":"var","name":"T"}],"return":{"kind":"bool"}},"has_default":false,"default":null},{"name":"items","type":{"kind":"list","element":{"kind":"var","name":"T"}},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":[],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_list.pia","hash":"sha256:85fd4128bc8c2166c4b893876154b00af5e129d5147421071f030f75851cf499"},{"kind":"function","name":"find","extern":null,"type_signature":"((T) -> bool, list[T]) -> option[T]","return_type":{"kind":"option","element":{"kind":"var","name":"T"}},"type_params":["T"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"predicate","type":{"kind":"fun","params":[{"kind":"var","name":"T"}],"return":{"kind":"bool"}},"has_default":false,"default":null},{"name":"items","type":{"kind":"list","element":{"kind":"var","name":"T"}},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":[],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_list.pia","hash":"sha256:85fd4128bc8c2166c4b893876154b00af5e129d5147421071f030f75851cf499"},{"kind":"function","name":"flatten","extern":null,"type_signature":"(list[list[T]]) -> list[T]","return_type":{"kind":"list","element":{"kind":"var","name":"T"}},"type_params":["T"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"items","type":{"kind":"list","element":{"kind":"list","element":{"kind":"var","name":"T"}}},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":[],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_list.pia","hash":"sha256:85fd4128bc8c2166c4b893876154b00af5e129d5147421071f030f75851cf499"},{"kind":"function","name":"is_sorted","extern":null,"type_signature":"(list[T]) -> bool","return_type":{"kind":"bool"},"type_params":["T"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[{"name":"T","constraints":["Ordered"]}],"params":[{"name":"items","type":{"kind":"list","element":{"kind":"var","name":"T"}},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":[],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_list.pia","hash":"sha256:85fd4128bc8c2166c4b893876154b00af5e129d5147421071f030f75851cf499"},{"kind":"function","name":"map","extern":null,"type_signature":"((T) -> U, list[T]) -> list[U]","return_type":{"kind":"list","element":{"kind":"var","name":"U"}},"type_params":["T","U"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"transform","type":{"kind":"fun","params":[{"kind":"var","name":"T"}],"return":{"kind":"var","name":"U"}},"has_default":false,"default":null},{"name":"items","type":{"kind":"list","element":{"kind":"var","name":"T"}},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":[],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_list.pia","hash":"sha256:85fd4128bc8c2166c4b893876154b00af5e129d5147421071f030f75851cf499"},{"kind":"function","name":"max_value","extern":null,"type_signature":"(list[int]) -> option[int]","return_type":{"kind":"option","element":{"kind":"int"}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"items","type":{"kind":"list","element":{"kind":"int"}},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":[],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_list.pia","hash":"sha256:85fd4128bc8c2166c4b893876154b00af5e129d5147421071f030f75851cf499"},{"kind":"function","name":"min_value","extern":null,"type_signature":"(list[int]) -> option[int]","return_type":{"kind":"option","element":{"kind":"int"}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"items","type":{"kind":"list","element":{"kind":"int"}},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":[],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_list.pia","hash":"sha256:85fd4128bc8c2166c4b893876154b00af5e129d5147421071f030f75851cf499"},{"kind":"function","name":"product","extern":null,"type_signature":"(list[int]) -> int","return_type":{"kind":"int"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"items","type":{"kind":"list","element":{"kind":"int"}},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":[],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_list.pia","hash":"sha256:85fd4128bc8c2166c4b893876154b00af5e129d5147421071f030f75851cf499"},{"kind":"function","name":"range","extern":null,"type_signature":"(int, int) -> list[int]","return_type":{"kind":"list","element":{"kind":"int"}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"start","type":{"kind":"int"},"has_default":false,"default":null},{"name":"stop","type":{"kind":"int"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":[],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_list.pia","hash":"sha256:85fd4128bc8c2166c4b893876154b00af5e129d5147421071f030f75851cf499"},{"kind":"function","name":"reverse","extern":null,"type_signature":"(list[T]) -> list[T]","return_type":{"kind":"list","element":{"kind":"var","name":"T"}},"type_params":["T"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"items","type":{"kind":"list","element":{"kind":"var","name":"T"}},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":[],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_list.pia","hash":"sha256:85fd4128bc8c2166c4b893876154b00af5e129d5147421071f030f75851cf499"},{"kind":"function","name":"sort","extern":null,"type_signature":"(list[T]) -> list[T]","return_type":{"kind":"list","element":{"kind":"var","name":"T"}},"type_params":["T"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[{"name":"T","constraints":["Ordered"]}],"params":[{"name":"items","type":{"kind":"list","element":{"kind":"var","name":"T"}},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":[],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_list.pia","hash":"sha256:85fd4128bc8c2166c4b893876154b00af5e129d5147421071f030f75851cf499"},{"kind":"function","name":"sort_by","extern":null,"type_signature":"(list[T], (T) -> U) -> list[T]","return_type":{"kind":"list","element":{"kind":"var","name":"T"}},"type_params":["T","U"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[{"name":"U","constraints":["Ordered"]}],"params":[{"name":"items","type":{"kind":"list","element":{"kind":"var","name":"T"}},"has_default":false,"default":null},{"name":"key","type":{"kind":"fun","params":[{"kind":"var","name":"T"}],"return":{"kind":"var","name":"U"}},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":[],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_list.pia","hash":"sha256:85fd4128bc8c2166c4b893876154b00af5e129d5147421071f030f75851cf499"},{"kind":"function","name":"sort_descending","extern":null,"type_signature":"(list[T]) -> list[T]","return_type":{"kind":"list","element":{"kind":"var","name":"T"}},"type_params":["T"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[{"name":"T","constraints":["Ordered"]}],"params":[{"name":"items","type":{"kind":"list","element":{"kind":"var","name":"T"}},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":[],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_list.pia","hash":"sha256:85fd4128bc8c2166c4b893876154b00af5e129d5147421071f030f75851cf499"},{"kind":"function","name":"sum","extern":null,"type_signature":"(list[int]) -> int","return_type":{"kind":"int"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"items","type":{"kind":"list","element":{"kind":"int"}},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":[],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_list.pia","hash":"sha256:85fd4128bc8c2166c4b893876154b00af5e129d5147421071f030f75851cf499"},{"kind":"function","name":"take","extern":null,"type_signature":"(list[T], int) -> list[T]","return_type":{"kind":"list","element":{"kind":"var","name":"T"}},"type_params":["T"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"items","type":{"kind":"list","element":{"kind":"var","name":"T"}},"has_default":false,"default":null},{"name":"count","type":{"kind":"int"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":[],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_list.pia","hash":"sha256:85fd4128bc8c2166c4b893876154b00af5e129d5147421071f030f75851cf499"},{"kind":"function","name":"unique","extern":null,"type_signature":"(list[T]) -> list[T]","return_type":{"kind":"list","element":{"kind":"var","name":"T"}},"type_params":["T"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"items","type":{"kind":"list","element":{"kind":"var","name":"T"}},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":[],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_list.pia","hash":"sha256:85fd4128bc8c2166c4b893876154b00af5e129d5147421071f030f75851cf499"},{"kind":"function","name":"zip","extern":null,"type_signature":"(list[T], list[U]) -> list[(T, U)]","return_type":{"kind":"list","element":{"kind":"tuple","items":[{"kind":"var","name":"T"},{"kind":"var","name":"U"}]}},"type_params":["T","U"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"left","type":{"kind":"list","element":{"kind":"var","name":"T"}},"has_default":false,"default":null},{"name":"right","type":{"kind":"list","element":{"kind":"var","name":"U"}},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":[],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_list.pia","hash":"sha256:85fd4128bc8c2166c4b893876154b00af5e129d5147421071f030f75851cf499"}],"dependencies":[],"expose_list":["map","filter","reverse","append","flatten","range","sum","product","any","every","find","max_value","min_value","take","drop","zip","contains","unique","sort","sort_by","sort_descending","is_sorted"],"confirm":[]}
```
