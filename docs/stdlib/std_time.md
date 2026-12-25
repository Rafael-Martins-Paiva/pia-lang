# std_time

Checked Pia contract for `stdlib/std_time.pia`.

## format_iso_utc

```pia
(std_time::DateTime) -> str
```

Format Unix seconds as ISO-8601 UTC (YYYY-MM-DDTHH:MM:SSZ).

## now_monotonic_ms

```pia
() -> int
```

Monotonic clock in milliseconds (never goes backwards).

## now_unix

```pia
() -> int
```

Seconds since the Unix epoch (wall clock).

## sleep_ms

```pia
(int) -> unit
```

Sleep for the given number of milliseconds; negative values do not sleep.

## unix_to_utc

```pia
(int) -> std_time::DateTime
```

Proleptic Gregorian calendar conversion (Howard Hinnant's
civil-from-days algorithm), valid for negative timestamps too:
-1 is 1969-12-31T23:59:59Z, not 1970-01-01 minus a truncated day.
Convert Unix seconds to a proleptic Gregorian UTC DateTime (negative timestamps included).

## DateTime

```pia
DateTime
```

Broken-down UTC date-time (proleptic Gregorian calendar).

## Contract

```json
{"schema_version":"0.1","module":{"name":"std_time","version":"0.1.0","origin":"stdlib/std_time.pia","package":null,"hash":"sha256:282653db7ed2e352ff125eab117de2afd4e4dda6dec844f216574276297d7d56","provenance_signature":null,"trust_root":null,"allowlist":[],"policy":{"no_expose_all":false,"no_expose_all_in_release":false,"require_trusted_imports":false,"no_ambient_capabilities":false,"no_dynamic_eval":false,"extra":[]}},"module_cap_ceiling":["time"],"module_effects":["time","fail"],"module_privileges":[{"name":"time.read","params":[]},{"name":"time.sleep","params":[]}],"trust":[],"exposed_items":[{"kind":"function","name":"format_iso_utc","extern":null,"type_signature":"(std_time::DateTime) -> str","return_type":{"kind":"str"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"named","name":"std_time::DateTime","args":[]},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":["time"],"effects":["fail"],"caller_required_effect":["fail"],"effect_module_ceiling":["fail","time"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[{"name":"time.read","params":[]},{"name":"time.sleep","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_time.pia","hash":"sha256:282653db7ed2e352ff125eab117de2afd4e4dda6dec844f216574276297d7d56"},{"kind":"function","name":"now_monotonic_ms","extern":null,"type_signature":"() -> int","return_type":{"kind":"int"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[],"required_cap":["time"],"caller_required_cap":["time"],"module_cap_ceiling":["time"],"effects":["time"],"caller_required_effect":["time"],"effect_module_ceiling":["fail","time"],"privileges":[{"name":"time.read","params":[]}],"caller_required_privileges":[{"name":"time.read","params":[]}],"module_privilege_ceiling":[{"name":"time.read","params":[]},{"name":"time.sleep","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_time.pia","hash":"sha256:282653db7ed2e352ff125eab117de2afd4e4dda6dec844f216574276297d7d56"},{"kind":"function","name":"now_unix","extern":null,"type_signature":"() -> int","return_type":{"kind":"int"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[],"required_cap":["time"],"caller_required_cap":["time"],"module_cap_ceiling":["time"],"effects":["time"],"caller_required_effect":["time"],"effect_module_ceiling":["fail","time"],"privileges":[{"name":"time.read","params":[]}],"caller_required_privileges":[{"name":"time.read","params":[]}],"module_privilege_ceiling":[{"name":"time.read","params":[]},{"name":"time.sleep","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_time.pia","hash":"sha256:282653db7ed2e352ff125eab117de2afd4e4dda6dec844f216574276297d7d56"},{"kind":"function","name":"sleep_ms","extern":null,"type_signature":"(int) -> unit","return_type":{"kind":"unit"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"milliseconds","type":{"kind":"int"},"has_default":false,"default":null}],"required_cap":["time"],"caller_required_cap":["time"],"module_cap_ceiling":["time"],"effects":["time"],"caller_required_effect":["time"],"effect_module_ceiling":["fail","time"],"privileges":[{"name":"time.sleep","params":[]}],"caller_required_privileges":[{"name":"time.sleep","params":[]}],"module_privilege_ceiling":[{"name":"time.read","params":[]},{"name":"time.sleep","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_time.pia","hash":"sha256:282653db7ed2e352ff125eab117de2afd4e4dda6dec844f216574276297d7d56"},{"kind":"function","name":"unix_to_utc","extern":null,"type_signature":"(int) -> std_time::DateTime","return_type":{"kind":"named","name":"std_time::DateTime","args":[]},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"unix_seconds","type":{"kind":"int"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":["time"],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail","time"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[{"name":"time.read","params":[]},{"name":"time.sleep","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_time.pia","hash":"sha256:282653db7ed2e352ff125eab117de2afd4e4dda6dec844f216574276297d7d56"},{"kind":"record","name":"DateTime","type_signature":"DateTime","type_params":[],"type_param_constraints":[],"linear":false,"derive":[],"fields":[{"name":"year","type":{"kind":"int"},"exposed":true,"has_default":false,"default":null},{"name":"month","type":{"kind":"int"},"exposed":true,"has_default":false,"default":null},{"name":"day","type":{"kind":"int"},"exposed":true,"has_default":false,"default":null},{"name":"hour","type":{"kind":"int"},"exposed":true,"has_default":false,"default":null},{"name":"minute","type":{"kind":"int"},"exposed":true,"has_default":false,"default":null},{"name":"second","type":{"kind":"int"},"exposed":true,"has_default":false,"default":null}],"constructors":[{"name":"DateTime","params":[{"name":"year","type":{"kind":"int"},"has_default":false,"default":null},{"name":"month","type":{"kind":"int"},"has_default":false,"default":null},{"name":"day","type":{"kind":"int"},"has_default":false,"default":null},{"name":"hour","type":{"kind":"int"},"has_default":false,"default":null},{"name":"minute","type":{"kind":"int"},"has_default":false,"default":null},{"name":"second","type":{"kind":"int"},"has_default":false,"default":null}],"exposed":true}],"origin":"stdlib/std_time.pia","hash":"sha256:282653db7ed2e352ff125eab117de2afd4e4dda6dec844f216574276297d7d56"}],"dependencies":["std_time::DateTime"],"expose_list":["now_unix","now_monotonic_ms","sleep_ms","DateTime","unix_to_utc","format_iso_utc"],"confirm":[]}
```
