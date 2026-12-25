# std_path

Checked Pia contract for `stdlib/std_path.pia`.

## PathError

```pia
PathError
```

Typed confinement errors (ADR 0007 section 2).

## basename

```pia
(str) -> str
```

Final component of a path ("" for the empty path).

## confine

```pia
(str, str) -> result[FilePathSafe, std_path::PathError]
```

Join root and a relative path, rejecting absolute paths and escapes (Err(PathError)); the result is a FilePathSafe.

## dirname

```pia
(str) -> str
```

Parent component of a path ("." when there is none).

## extension

```pia
(str) -> str
```

Extension including the dot ("a.tar.gz" -> ".gz"), or "" when none.

## is_absolute

```pia
(str) -> bool
```

True when the path starts with '/'.

## is_within

```pia
(str, str) -> bool
```

True when path is root itself or lexically under root.

## join

```pia
(str, str) -> str
```

Join base and part with '/', unless part is absolute (then part wins) or either side is empty.

## normalize

```pia
(str) -> str
```

Lexically normalize redundant slashes and '.'/'..' segments (no symlink resolution).

## path_error_text

```pia
(std_path::PathError) -> str
```

Canonical message for a PathError.

## Contract

```json
{"schema_version":"0.1","module":{"name":"std_path","version":"0.1.0","origin":"stdlib/std_path.pia","package":null,"hash":"sha256:7a4f6b6d7f7a14b6e8038c6ca13c27ad283b3ca591f32fcf582bd8de359859e0","provenance_signature":null,"trust_root":null,"allowlist":[],"policy":{"no_expose_all":false,"no_expose_all_in_release":false,"require_trusted_imports":false,"no_ambient_capabilities":false,"no_dynamic_eval":false,"extra":[]}},"module_cap_ceiling":[],"module_effects":["fail"],"module_privileges":null,"trust":[],"exposed_items":[{"kind":"enum","name":"PathError","type_signature":"PathError","type_params":[],"type_param_constraints":[],"linear":false,"derive":["show","eq"],"fields":[],"constructors":[{"name":"AbsoluteNotAllowed","params":[],"exposed":true},{"name":"EscapesRoot","params":[],"exposed":true},{"name":"InvalidPath","params":[],"exposed":true},{"name":"Other","params":[{"name":"message","type":{"kind":"str"}}],"exposed":true}],"origin":"stdlib/std_path.pia","hash":"sha256:7a4f6b6d7f7a14b6e8038c6ca13c27ad283b3ca591f32fcf582bd8de359859e0"},{"kind":"function","name":"basename","extern":null,"type_signature":"(str) -> str","return_type":{"kind":"str"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"path","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_path.pia","hash":"sha256:7a4f6b6d7f7a14b6e8038c6ca13c27ad283b3ca591f32fcf582bd8de359859e0"},{"kind":"function","name":"confine","extern":null,"type_signature":"(str, str) -> result[FilePathSafe, std_path::PathError]","return_type":{"kind":"result","ok":{"kind":"named","name":"FilePathSafe","args":[]},"error":{"kind":"named","name":"std_path::PathError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"root","type":{"kind":"str"},"has_default":false,"default":null},{"name":"path","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":["fail"],"caller_required_effect":["fail"],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_path.pia","hash":"sha256:7a4f6b6d7f7a14b6e8038c6ca13c27ad283b3ca591f32fcf582bd8de359859e0"},{"kind":"function","name":"dirname","extern":null,"type_signature":"(str) -> str","return_type":{"kind":"str"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"path","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_path.pia","hash":"sha256:7a4f6b6d7f7a14b6e8038c6ca13c27ad283b3ca591f32fcf582bd8de359859e0"},{"kind":"function","name":"extension","extern":null,"type_signature":"(str) -> str","return_type":{"kind":"str"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"path","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_path.pia","hash":"sha256:7a4f6b6d7f7a14b6e8038c6ca13c27ad283b3ca591f32fcf582bd8de359859e0"},{"kind":"function","name":"is_absolute","extern":null,"type_signature":"(str) -> bool","return_type":{"kind":"bool"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"path","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_path.pia","hash":"sha256:7a4f6b6d7f7a14b6e8038c6ca13c27ad283b3ca591f32fcf582bd8de359859e0"},{"kind":"function","name":"is_within","extern":null,"type_signature":"(str, str) -> bool","return_type":{"kind":"bool"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"root","type":{"kind":"str"},"has_default":false,"default":null},{"name":"path","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":["fail"],"caller_required_effect":["fail"],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_path.pia","hash":"sha256:7a4f6b6d7f7a14b6e8038c6ca13c27ad283b3ca591f32fcf582bd8de359859e0"},{"kind":"function","name":"join","extern":null,"type_signature":"(str, str) -> str","return_type":{"kind":"str"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"base","type":{"kind":"str"},"has_default":false,"default":null},{"name":"part","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_path.pia","hash":"sha256:7a4f6b6d7f7a14b6e8038c6ca13c27ad283b3ca591f32fcf582bd8de359859e0"},{"kind":"function","name":"normalize","extern":null,"type_signature":"(str) -> str","return_type":{"kind":"str"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"path","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":["fail"],"caller_required_effect":["fail"],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_path.pia","hash":"sha256:7a4f6b6d7f7a14b6e8038c6ca13c27ad283b3ca591f32fcf582bd8de359859e0"},{"kind":"function","name":"path_error_text","extern":null,"type_signature":"(std_path::PathError) -> str","return_type":{"kind":"str"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"error","type":{"kind":"named","name":"std_path::PathError","args":[]},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_path.pia","hash":"sha256:7a4f6b6d7f7a14b6e8038c6ca13c27ad283b3ca591f32fcf582bd8de359859e0"}],"dependencies":["std_path::PathError"],"expose_list":["PathError","AbsoluteNotAllowed","EscapesRoot","InvalidPath","Other","path_error_text","join","basename","dirname","extension","is_absolute","normalize","is_within","confine"],"confirm":[]}
```
