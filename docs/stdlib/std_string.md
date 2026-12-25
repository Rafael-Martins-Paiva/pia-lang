# std_string

Checked Pia contract for `stdlib/std_string.pia`.

## UnicodeError

```pia
UnicodeError
```

## builder_build

```pia
(std_string_builder::StringBuilder) -> str
```

## builder_len

```pia
(std_string_builder::StringBuilder) -> int
```

## builder_push

```pia
(std_string_builder::StringBuilder, str) -> unit
```

## capitalize

```pia
(str) -> str
```

First character uppercased (ASCII), the rest lowercased (ASCII).

## center

```pia
(str, int, str) -> str
```

Center in width with fill (exactly one character, else panic); odd padding goes right.

## char_count

```pia
(str) -> int
```

## codepoints

```pia
(str) -> list[int]
```

## ends_with

```pia
(str, str) -> bool
```

True when value ends with suffix.

## from_codepoints

```pia
(list[int]) -> result[str, std_string_unicode::UnicodeError]
```

## is_empty

```pia
(str) -> bool
```

True when the string has length 0.

## join

```pia
(list[str], str) -> str
```

Join values with separator between them.

## lines

```pia
(str) -> list[str]
```

Lines of the text split on '\n' (a trailing newline does not add an empty line).

## lower

```pia
(str) -> str
```

ASCII lowercase (no locale/Unicode case folding).

## lower_unicode

```pia
(str) -> str
```

## new_builder

```pia
() -> std_string_builder::StringBuilder
```

## pad_left

```pia
(str, int, str) -> str
```

Pad on the left to width with fill (exactly one character, else panic); never truncates.

## pad_right

```pia
(str, int, str) -> str
```

Pad on the right to width with fill (exactly one character, else panic); never truncates.

## quote

```pia
(str) -> str
```

Double-quoted form of the string with '"' escaped.

## repeat

```pia
(str, int) -> str
```

value repeated count times (empty when count <= 0).

## replace

```pia
(str, str, str) -> str
```

Replace non-overlapping occurrences of before with after, left to right; panics when before is empty.

## slice

```pia
(str, int, int) -> str
```

## split

```pia
(str, str) -> list[str]
```

Split on separator, preserving empty segments (including a trailing one); panics when separator is empty.

## starts_with

```pia
(str, str) -> bool
```

True when value begins with prefix.

## trim

```pia
(str) -> str
```

Strip ASCII whitespace (space, \t, \n, \r, \x0b, \x0c) from both ends.

## truncate

```pia
(str, int, str) -> str
```

Shorten to at most max_length bytes, ending with suffix when truncation happens.

## try_parse_float

```pia
(str) -> option[float]
```

Parse a float like to_float but return None instead of aborting on invalid input.

## try_parse_int

```pia
(str) -> option[int]
```

Fallible parsing for untrusted input: same grammar as the core
`to_int`/`to_float` conversions (optional sign, whole string
consumed, no leading whitespace; floats also accept a fraction
and/or exponent), but invalid or out-of-range input yields `None`
instead of aborting the process. Trim surrounding whitespace with
`trim` first if the input may carry it.
Parse an int like to_int but return None instead of aborting on invalid input.

## unicode_error_text

```pia
(std_string_unicode::UnicodeError) -> str
```

## upper

```pia
(str) -> str
```

ASCII uppercase (no locale/Unicode case folding).

## upper_unicode

```pia
(str) -> str
```

## utf8_valid

```pia
(str) -> bool
```

## word_count

```pia
(str) -> int
```

Number of whitespace-separated words.

## words

```pia
(str) -> list[str]
```

Whitespace-separated words (runs of ASCII whitespace collapse).

## StringBuilder

```pia
StringBuilder
```

## Contract

```json
{"schema_version":"0.1","module":{"name":"std_string","version":"0.1.0","origin":"stdlib/std_string.pia","package":null,"hash":"sha256:3fa36884f26ae57136ffa0ab89cc5d30eb4466abfdcebbff788f2587802db28a","provenance_signature":null,"trust_root":null,"allowlist":[],"policy":{"no_expose_all":false,"no_expose_all_in_release":false,"require_trusted_imports":false,"no_ambient_capabilities":false,"no_dynamic_eval":false,"extra":[]}},"module_cap_ceiling":[],"module_effects":["fail"],"module_privileges":null,"trust":[],"exposed_items":[{"kind":"enum","name":"UnicodeError","type_signature":"UnicodeError","type_params":[],"type_param_constraints":[],"linear":false,"derive":["show","eq"],"fields":[],"constructors":[{"name":"InvalidCodepoint","params":[{"name":"codepoint","type":{"kind":"int"}}],"exposed":true}],"origin":"stdlib/std_string.pia","hash":"sha256:3fa36884f26ae57136ffa0ab89cc5d30eb4466abfdcebbff788f2587802db28a"},{"kind":"function","name":"builder_build","extern":null,"type_signature":"(std_string_builder::StringBuilder) -> str","return_type":{"kind":"str"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"builder","type":{"kind":"named","name":"std_string_builder::StringBuilder","args":[]},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_string.pia","hash":"sha256:3fa36884f26ae57136ffa0ab89cc5d30eb4466abfdcebbff788f2587802db28a"},{"kind":"function","name":"builder_len","extern":null,"type_signature":"(std_string_builder::StringBuilder) -> int","return_type":{"kind":"int"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"builder","type":{"kind":"named","name":"std_string_builder::StringBuilder","args":[]},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_string.pia","hash":"sha256:3fa36884f26ae57136ffa0ab89cc5d30eb4466abfdcebbff788f2587802db28a"},{"kind":"function","name":"builder_push","extern":null,"type_signature":"(std_string_builder::StringBuilder, str) -> unit","return_type":{"kind":"unit"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"builder","type":{"kind":"named","name":"std_string_builder::StringBuilder","args":[]},"has_default":false,"default":null},{"name":"chunk","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_string.pia","hash":"sha256:3fa36884f26ae57136ffa0ab89cc5d30eb4466abfdcebbff788f2587802db28a"},{"kind":"function","name":"capitalize","extern":null,"type_signature":"(str) -> str","return_type":{"kind":"str"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_string.pia","hash":"sha256:3fa36884f26ae57136ffa0ab89cc5d30eb4466abfdcebbff788f2587802db28a"},{"kind":"function","name":"center","extern":null,"type_signature":"(str, int, str) -> str","return_type":{"kind":"str"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"str"},"has_default":false,"default":null},{"name":"width","type":{"kind":"int"},"has_default":false,"default":null},{"name":"fill","type":{"kind":"str"},"has_default":true,"default":{"kind":"str","value":" "}}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":["fail"],"caller_required_effect":["fail"],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_string.pia","hash":"sha256:3fa36884f26ae57136ffa0ab89cc5d30eb4466abfdcebbff788f2587802db28a"},{"kind":"function","name":"char_count","extern":null,"type_signature":"(str) -> int","return_type":{"kind":"int"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"text","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_string.pia","hash":"sha256:3fa36884f26ae57136ffa0ab89cc5d30eb4466abfdcebbff788f2587802db28a"},{"kind":"function","name":"codepoints","extern":null,"type_signature":"(str) -> list[int]","return_type":{"kind":"list","element":{"kind":"int"}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"text","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_string.pia","hash":"sha256:3fa36884f26ae57136ffa0ab89cc5d30eb4466abfdcebbff788f2587802db28a"},{"kind":"function","name":"ends_with","extern":null,"type_signature":"(str, str) -> bool","return_type":{"kind":"bool"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"str"},"has_default":false,"default":null},{"name":"suffix","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_string.pia","hash":"sha256:3fa36884f26ae57136ffa0ab89cc5d30eb4466abfdcebbff788f2587802db28a"},{"kind":"function","name":"from_codepoints","extern":null,"type_signature":"(list[int]) -> result[str, std_string_unicode::UnicodeError]","return_type":{"kind":"result","ok":{"kind":"str"},"error":{"kind":"named","name":"std_string_unicode::UnicodeError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"values","type":{"kind":"list","element":{"kind":"int"}},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_string.pia","hash":"sha256:3fa36884f26ae57136ffa0ab89cc5d30eb4466abfdcebbff788f2587802db28a"},{"kind":"function","name":"is_empty","extern":null,"type_signature":"(str) -> bool","return_type":{"kind":"bool"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_string.pia","hash":"sha256:3fa36884f26ae57136ffa0ab89cc5d30eb4466abfdcebbff788f2587802db28a"},{"kind":"function","name":"join","extern":null,"type_signature":"(list[str], str) -> str","return_type":{"kind":"str"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"values","type":{"kind":"list","element":{"kind":"str"}},"has_default":false,"default":null},{"name":"separator","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_string.pia","hash":"sha256:3fa36884f26ae57136ffa0ab89cc5d30eb4466abfdcebbff788f2587802db28a"},{"kind":"function","name":"lines","extern":null,"type_signature":"(str) -> list[str]","return_type":{"kind":"list","element":{"kind":"str"}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":["fail"],"caller_required_effect":["fail"],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_string.pia","hash":"sha256:3fa36884f26ae57136ffa0ab89cc5d30eb4466abfdcebbff788f2587802db28a"},{"kind":"function","name":"lower","extern":null,"type_signature":"(str) -> str","return_type":{"kind":"str"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_string.pia","hash":"sha256:3fa36884f26ae57136ffa0ab89cc5d30eb4466abfdcebbff788f2587802db28a"},{"kind":"function","name":"lower_unicode","extern":null,"type_signature":"(str) -> str","return_type":{"kind":"str"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"text","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_string.pia","hash":"sha256:3fa36884f26ae57136ffa0ab89cc5d30eb4466abfdcebbff788f2587802db28a"},{"kind":"function","name":"new_builder","extern":null,"type_signature":"() -> std_string_builder::StringBuilder","return_type":{"kind":"named","name":"std_string_builder::StringBuilder","args":[]},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_string.pia","hash":"sha256:3fa36884f26ae57136ffa0ab89cc5d30eb4466abfdcebbff788f2587802db28a"},{"kind":"function","name":"pad_left","extern":null,"type_signature":"(str, int, str) -> str","return_type":{"kind":"str"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"str"},"has_default":false,"default":null},{"name":"width","type":{"kind":"int"},"has_default":false,"default":null},{"name":"fill","type":{"kind":"str"},"has_default":true,"default":{"kind":"str","value":" "}}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":["fail"],"caller_required_effect":["fail"],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_string.pia","hash":"sha256:3fa36884f26ae57136ffa0ab89cc5d30eb4466abfdcebbff788f2587802db28a"},{"kind":"function","name":"pad_right","extern":null,"type_signature":"(str, int, str) -> str","return_type":{"kind":"str"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"str"},"has_default":false,"default":null},{"name":"width","type":{"kind":"int"},"has_default":false,"default":null},{"name":"fill","type":{"kind":"str"},"has_default":true,"default":{"kind":"str","value":" "}}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":["fail"],"caller_required_effect":["fail"],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_string.pia","hash":"sha256:3fa36884f26ae57136ffa0ab89cc5d30eb4466abfdcebbff788f2587802db28a"},{"kind":"function","name":"quote","extern":null,"type_signature":"(str) -> str","return_type":{"kind":"str"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":["fail"],"caller_required_effect":["fail"],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_string.pia","hash":"sha256:3fa36884f26ae57136ffa0ab89cc5d30eb4466abfdcebbff788f2587802db28a"},{"kind":"function","name":"repeat","extern":null,"type_signature":"(str, int) -> str","return_type":{"kind":"str"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"str"},"has_default":false,"default":null},{"name":"count","type":{"kind":"int"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_string.pia","hash":"sha256:3fa36884f26ae57136ffa0ab89cc5d30eb4466abfdcebbff788f2587802db28a"},{"kind":"function","name":"replace","extern":null,"type_signature":"(str, str, str) -> str","return_type":{"kind":"str"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"str"},"has_default":false,"default":null},{"name":"before","type":{"kind":"str"},"has_default":false,"default":null},{"name":"after","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":["fail"],"caller_required_effect":["fail"],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_string.pia","hash":"sha256:3fa36884f26ae57136ffa0ab89cc5d30eb4466abfdcebbff788f2587802db28a"},{"kind":"function","name":"slice","extern":null,"type_signature":"(str, int, int) -> str","return_type":{"kind":"str"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"str"},"has_default":false,"default":null},{"name":"start","type":{"kind":"int"},"has_default":false,"default":null},{"name":"stop","type":{"kind":"int"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_string.pia","hash":"sha256:3fa36884f26ae57136ffa0ab89cc5d30eb4466abfdcebbff788f2587802db28a"},{"kind":"function","name":"split","extern":null,"type_signature":"(str, str) -> list[str]","return_type":{"kind":"list","element":{"kind":"str"}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"str"},"has_default":false,"default":null},{"name":"separator","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":["fail"],"caller_required_effect":["fail"],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_string.pia","hash":"sha256:3fa36884f26ae57136ffa0ab89cc5d30eb4466abfdcebbff788f2587802db28a"},{"kind":"function","name":"starts_with","extern":null,"type_signature":"(str, str) -> bool","return_type":{"kind":"bool"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"str"},"has_default":false,"default":null},{"name":"prefix","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_string.pia","hash":"sha256:3fa36884f26ae57136ffa0ab89cc5d30eb4466abfdcebbff788f2587802db28a"},{"kind":"function","name":"trim","extern":null,"type_signature":"(str) -> str","return_type":{"kind":"str"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_string.pia","hash":"sha256:3fa36884f26ae57136ffa0ab89cc5d30eb4466abfdcebbff788f2587802db28a"},{"kind":"function","name":"truncate","extern":null,"type_signature":"(str, int, str) -> str","return_type":{"kind":"str"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"str"},"has_default":false,"default":null},{"name":"max_length","type":{"kind":"int"},"has_default":false,"default":null},{"name":"suffix","type":{"kind":"str"},"has_default":true,"default":{"kind":"str","value":"..."}}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_string.pia","hash":"sha256:3fa36884f26ae57136ffa0ab89cc5d30eb4466abfdcebbff788f2587802db28a"},{"kind":"function","name":"try_parse_float","extern":null,"type_signature":"(str) -> option[float]","return_type":{"kind":"option","element":{"kind":"float"}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_string.pia","hash":"sha256:3fa36884f26ae57136ffa0ab89cc5d30eb4466abfdcebbff788f2587802db28a"},{"kind":"function","name":"try_parse_int","extern":null,"type_signature":"(str) -> option[int]","return_type":{"kind":"option","element":{"kind":"int"}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_string.pia","hash":"sha256:3fa36884f26ae57136ffa0ab89cc5d30eb4466abfdcebbff788f2587802db28a"},{"kind":"function","name":"unicode_error_text","extern":null,"type_signature":"(std_string_unicode::UnicodeError) -> str","return_type":{"kind":"str"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"error","type":{"kind":"named","name":"std_string_unicode::UnicodeError","args":[]},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_string.pia","hash":"sha256:3fa36884f26ae57136ffa0ab89cc5d30eb4466abfdcebbff788f2587802db28a"},{"kind":"function","name":"upper","extern":null,"type_signature":"(str) -> str","return_type":{"kind":"str"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_string.pia","hash":"sha256:3fa36884f26ae57136ffa0ab89cc5d30eb4466abfdcebbff788f2587802db28a"},{"kind":"function","name":"upper_unicode","extern":null,"type_signature":"(str) -> str","return_type":{"kind":"str"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"text","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_string.pia","hash":"sha256:3fa36884f26ae57136ffa0ab89cc5d30eb4466abfdcebbff788f2587802db28a"},{"kind":"function","name":"utf8_valid","extern":null,"type_signature":"(str) -> bool","return_type":{"kind":"bool"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"text","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_string.pia","hash":"sha256:3fa36884f26ae57136ffa0ab89cc5d30eb4466abfdcebbff788f2587802db28a"},{"kind":"function","name":"word_count","extern":null,"type_signature":"(str) -> int","return_type":{"kind":"int"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_string.pia","hash":"sha256:3fa36884f26ae57136ffa0ab89cc5d30eb4466abfdcebbff788f2587802db28a"},{"kind":"function","name":"words","extern":null,"type_signature":"(str) -> list[str]","return_type":{"kind":"list","element":{"kind":"str"}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_string.pia","hash":"sha256:3fa36884f26ae57136ffa0ab89cc5d30eb4466abfdcebbff788f2587802db28a"},{"kind":"opaque","name":"StringBuilder","type_signature":"StringBuilder","type_params":[],"type_param_constraints":[],"linear":false,"derive":[],"fields":[],"constructors":[],"origin":"stdlib/std_string.pia","hash":"sha256:3fa36884f26ae57136ffa0ab89cc5d30eb4466abfdcebbff788f2587802db28a"}],"dependencies":["std_string_builder::StringBuilder","std_string_unicode::UnicodeError"],"expose_list":["repeat","pad_left","pad_right","center","truncate","slice","capitalize","lines","words","is_empty","word_count","quote","trim","lower","upper","starts_with","ends_with","replace","split","join","try_parse_int","try_parse_float","codepoints","char_count","utf8_valid","from_codepoints","UnicodeError","InvalidCodepoint","unicode_error_text","lower_unicode","upper_unicode","StringBuilder","new_builder","builder_push","builder_build","builder_len"],"confirm":[]}
```
