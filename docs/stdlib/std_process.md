# std_process

Checked Pia contract for `stdlib/std_process.pia`.

## ProcessError

```pia
ProcessError
```

Typed process errors (ADR 0007 section 2).

## command

```pia
(str, list[str]) -> result[ShellCommand, std_process::ProcessError]
```

Build a ShellCommand from a program and argv (no shell). Validation failures are Err(ProcessError).

## command_with_cwd

```pia
(str, list[str], str) -> result[ShellCommand, std_process::ProcessError]
```

command with an explicit working directory.

## command_with_env

```pia
(str, list[str], list[(str, str)]) -> result[ShellCommand, std_process::ProcessError]
```

command with explicit KEY=value environment additions.

## process_error_text

```pia
(std_process::ProcessError) -> str
```

Canonical message for a ProcessError.

## run

```pia
(ShellCommand) -> result[int, std_process::ProcessError]
```

Run a ShellCommand inheriting stdout/stderr; Ok(exit status) or Err(ProcessError).

## run_capture

```pia
(ShellCommand) -> result[std_process::ProcessOutput, std_process::ProcessError]
```

Run and capture stdout into CaptureResult{status, stdout}; stderr is inherited.

## ProcessOutput

```pia
ProcessOutput
```

Captured process result: exit status and stdout (stderr is inherited).

## Contract

```json
{"schema_version":"0.1","module":{"name":"std_process","version":"0.1.0","origin":"stdlib/std_process.pia","package":null,"hash":"sha256:e0d7bfbd2eaf7391f01aa41d848ff149c288cbdc7f997c92be70995079f6adf9","provenance_signature":null,"trust_root":null,"allowlist":[],"policy":{"no_expose_all":false,"no_expose_all_in_release":false,"require_trusted_imports":false,"no_ambient_capabilities":false,"no_dynamic_eval":false,"extra":[]}},"module_cap_ceiling":["process"],"module_effects":["process"],"module_privileges":[{"name":"process.exec","params":[]}],"trust":[],"exposed_items":[{"kind":"enum","name":"ProcessError","type_signature":"ProcessError","type_params":[],"type_param_constraints":[],"linear":false,"derive":["show","eq"],"fields":[],"constructors":[{"name":"InvalidProgram","params":[],"exposed":true},{"name":"InvalidArgument","params":[],"exposed":true},{"name":"EmptyCommand","params":[],"exposed":true},{"name":"ProgramNotFound","params":[],"exposed":true},{"name":"OutputTooLarge","params":[],"exposed":true},{"name":"CommandDidNotExit","params":[],"exposed":true},{"name":"Other","params":[{"name":"message","type":{"kind":"str"}}],"exposed":true}],"origin":"stdlib/std_process.pia","hash":"sha256:e0d7bfbd2eaf7391f01aa41d848ff149c288cbdc7f997c92be70995079f6adf9"},{"kind":"function","name":"command","extern":null,"type_signature":"(str, list[str]) -> result[ShellCommand, std_process::ProcessError]","return_type":{"kind":"result","ok":{"kind":"named","name":"ShellCommand","args":[]},"error":{"kind":"named","name":"std_process::ProcessError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"program","type":{"kind":"str"},"has_default":false,"default":null},{"name":"args","type":{"kind":"list","element":{"kind":"str"}},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":["process"],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["process"],"privileges":[{"name":"process.exec","params":[]}],"caller_required_privileges":[{"name":"process.exec","params":[]}],"module_privilege_ceiling":[{"name":"process.exec","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_process.pia","hash":"sha256:e0d7bfbd2eaf7391f01aa41d848ff149c288cbdc7f997c92be70995079f6adf9"},{"kind":"function","name":"command_with_cwd","extern":null,"type_signature":"(str, list[str], str) -> result[ShellCommand, std_process::ProcessError]","return_type":{"kind":"result","ok":{"kind":"named","name":"ShellCommand","args":[]},"error":{"kind":"named","name":"std_process::ProcessError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"program","type":{"kind":"str"},"has_default":false,"default":null},{"name":"args","type":{"kind":"list","element":{"kind":"str"}},"has_default":false,"default":null},{"name":"cwd","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":["process"],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["process"],"privileges":[{"name":"process.exec","params":[]}],"caller_required_privileges":[{"name":"process.exec","params":[]}],"module_privilege_ceiling":[{"name":"process.exec","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_process.pia","hash":"sha256:e0d7bfbd2eaf7391f01aa41d848ff149c288cbdc7f997c92be70995079f6adf9"},{"kind":"function","name":"command_with_env","extern":null,"type_signature":"(str, list[str], list[(str, str)]) -> result[ShellCommand, std_process::ProcessError]","return_type":{"kind":"result","ok":{"kind":"named","name":"ShellCommand","args":[]},"error":{"kind":"named","name":"std_process::ProcessError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"program","type":{"kind":"str"},"has_default":false,"default":null},{"name":"args","type":{"kind":"list","element":{"kind":"str"}},"has_default":false,"default":null},{"name":"env","type":{"kind":"list","element":{"kind":"tuple","items":[{"kind":"str"},{"kind":"str"}]}},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":["process"],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["process"],"privileges":[{"name":"process.exec","params":[]}],"caller_required_privileges":[{"name":"process.exec","params":[]}],"module_privilege_ceiling":[{"name":"process.exec","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_process.pia","hash":"sha256:e0d7bfbd2eaf7391f01aa41d848ff149c288cbdc7f997c92be70995079f6adf9"},{"kind":"function","name":"process_error_text","extern":null,"type_signature":"(std_process::ProcessError) -> str","return_type":{"kind":"str"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"error","type":{"kind":"named","name":"std_process::ProcessError","args":[]},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":["process"],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["process"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[{"name":"process.exec","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_process.pia","hash":"sha256:e0d7bfbd2eaf7391f01aa41d848ff149c288cbdc7f997c92be70995079f6adf9"},{"kind":"function","name":"run","extern":null,"type_signature":"(ShellCommand) -> result[int, std_process::ProcessError]","return_type":{"kind":"result","ok":{"kind":"int"},"error":{"kind":"named","name":"std_process::ProcessError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"cmd","type":{"kind":"named","name":"ShellCommand","args":[]},"has_default":false,"default":null}],"required_cap":["process"],"caller_required_cap":["process"],"module_cap_ceiling":["process"],"effects":["process"],"caller_required_effect":["process"],"effect_module_ceiling":["process"],"privileges":[{"name":"process.exec","params":[]}],"caller_required_privileges":[{"name":"process.exec","params":[]}],"module_privilege_ceiling":[{"name":"process.exec","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_process.pia","hash":"sha256:e0d7bfbd2eaf7391f01aa41d848ff149c288cbdc7f997c92be70995079f6adf9"},{"kind":"function","name":"run_capture","extern":null,"type_signature":"(ShellCommand) -> result[std_process::ProcessOutput, std_process::ProcessError]","return_type":{"kind":"result","ok":{"kind":"named","name":"std_process::ProcessOutput","args":[]},"error":{"kind":"named","name":"std_process::ProcessError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"cmd","type":{"kind":"named","name":"ShellCommand","args":[]},"has_default":false,"default":null}],"required_cap":["process"],"caller_required_cap":["process"],"module_cap_ceiling":["process"],"effects":["process"],"caller_required_effect":["process"],"effect_module_ceiling":["process"],"privileges":[{"name":"process.exec","params":[]}],"caller_required_privileges":[{"name":"process.exec","params":[]}],"module_privilege_ceiling":[{"name":"process.exec","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_process.pia","hash":"sha256:e0d7bfbd2eaf7391f01aa41d848ff149c288cbdc7f997c92be70995079f6adf9"},{"kind":"record","name":"ProcessOutput","type_signature":"ProcessOutput","type_params":[],"type_param_constraints":[],"linear":false,"derive":[],"fields":[{"name":"status","type":{"kind":"int"},"exposed":true,"has_default":false,"default":null},{"name":"stdout","type":{"kind":"str"},"exposed":true,"has_default":false,"default":null}],"constructors":[{"name":"ProcessOutput","params":[{"name":"status","type":{"kind":"int"},"has_default":false,"default":null},{"name":"stdout","type":{"kind":"str"},"has_default":false,"default":null}],"exposed":true}],"origin":"stdlib/std_process.pia","hash":"sha256:e0d7bfbd2eaf7391f01aa41d848ff149c288cbdc7f997c92be70995079f6adf9"}],"dependencies":["std_process::ProcessError","std_process::ProcessOutput"],"expose_list":["ProcessOutput","CaptureResult","ProcessError","InvalidProgram","InvalidArgument","EmptyCommand","ProgramNotFound","OutputTooLarge","CommandDidNotExit","Other","process_error_text","command","command_with_cwd","command_with_env","run","run_capture"],"confirm":[]}
```
