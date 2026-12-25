# std_fs

Checked Pia contract for `stdlib/std_fs.pia`.

## FsError

```pia
FsError
```

Typed filesystem errors (ADR 0007 section 2). The runtime
reports strerror text; the classifier below maps the stable
errno strings to variants and keeps anything else verbatim in
Other, so no information is lost.

## append

```pia
(str, str) -> result[unit, std_fs::FsError]
```

Append text to a file, creating it when missing.

## exists

```pia
(str) -> bool
```

True when the path exists (file or directory).

## fs_error_text

```pia
(std_fs::FsError) -> str
```

Canonical message for an FsError (Other passes its message through).

## is_dir

```pia
(str) -> bool
```

True when the path exists and is a directory.

## list_dir

```pia
(str) -> result[list[str], std_fs::FsError]
```

List directory entry names. Expected failures are Err(FsError).

## make_dir

```pia
(str) -> result[unit, std_fs::FsError]
```

Create a directory (parents must exist). Expected failures are Err(FsError).

## read_bytes

```pia
(str) -> result[bytes, std_fs::FsError]
```

Read a whole file as bytes. Expected failures are Err(FsError).

## read_chunks

```pia
(str, int) -> result[list[str], std_fs::FsError]
```

Read a file in chunks of at most chunk_size bytes (last chunk may be shorter).

## read_file

```pia
(str) -> result[str, std_fs::FsError]
```

Read a whole file as text. Expected failures are Err(FsError).

## read_file_safe

```pia
(FilePathSafe) -> result[str, std_fs::FsError]
```

read_file through a confined FilePathSafe path. The runtime opens
the path component-by-component with O_NOFOLLOW (fd-pinned
ancestors), so a symlink swapped in after confine() — including
the final component — fails instead of escaping the root.

## read_file_secret

```pia
(str) -> result[Secret[str], std_fs::FsError]
```

Like read_file, but the content is labeled Secret[str].

## remove

```pia
(str) -> result[unit, std_fs::FsError]
```

Remove a file or an empty directory. Expected failures are Err(FsError).

## rename

```pia
(str, str) -> result[unit, std_fs::FsError]
```

Rename from_path to to_path. Expected failures are Err(FsError).

## stat

```pia
(str) -> result[std_fs::FileInfo, std_fs::FsError]
```

Stat a path into FileInfo{size, is_dir, modified_unix_ms}.

## write_file

```pia
(str, str) -> result[unit, std_fs::FsError]
```

Write text to a file, truncating or creating it. Expected failures are Err(FsError).

## write_file_safe

```pia
(FilePathSafe, str) -> result[unit, std_fs::FsError]
```

write_file through a confined FilePathSafe path (same fd-confined
open; O_NOFOLLOW also refuses to write through a swapped-in link).

## FileInfo

```pia
FileInfo
```

File metadata: size in bytes, is_dir, modified_unix_ms (ms since epoch).

## Contract

```json
{"schema_version":"0.1","module":{"name":"std_fs","version":"0.1.0","origin":"stdlib/std_fs.pia","package":null,"hash":"sha256:6f5656d45de901b58b93091f6fb337b6029dbfcce56e0e78bcc5765c699e2d66","provenance_signature":null,"trust_root":null,"allowlist":[],"policy":{"no_expose_all":false,"no_expose_all_in_release":false,"require_trusted_imports":false,"no_ambient_capabilities":false,"no_dynamic_eval":false,"extra":[]}},"module_cap_ceiling":["fs"],"module_effects":["fs"],"module_privileges":[{"name":"filesystem.read","params":[]},{"name":"filesystem.write","params":[]}],"trust":[],"exposed_items":[{"kind":"enum","name":"FsError","type_signature":"FsError","type_params":[],"type_param_constraints":[],"linear":false,"derive":["show","eq"],"fields":[],"constructors":[{"name":"NotFound","params":[],"exposed":true},{"name":"PermissionDenied","params":[],"exposed":true},{"name":"IsDirectory","params":[],"exposed":true},{"name":"NotDirectory","params":[],"exposed":true},{"name":"AlreadyExists","params":[],"exposed":true},{"name":"DirectoryNotEmpty","params":[],"exposed":true},{"name":"InvalidPath","params":[],"exposed":true},{"name":"Other","params":[{"name":"message","type":{"kind":"str"}}],"exposed":true}],"origin":"stdlib/std_fs.pia","hash":"sha256:6f5656d45de901b58b93091f6fb337b6029dbfcce56e0e78bcc5765c699e2d66"},{"kind":"function","name":"append","extern":null,"type_signature":"(str, str) -> result[unit, std_fs::FsError]","return_type":{"kind":"result","ok":{"kind":"unit"},"error":{"kind":"named","name":"std_fs::FsError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"path","type":{"kind":"str"},"has_default":false,"default":null},{"name":"content","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":["fs"],"caller_required_cap":["fs"],"module_cap_ceiling":["fs"],"effects":["fs"],"caller_required_effect":["fs"],"effect_module_ceiling":["fs"],"privileges":[{"name":"filesystem.write","params":[]}],"caller_required_privileges":[{"name":"filesystem.write","params":[]}],"module_privilege_ceiling":[{"name":"filesystem.read","params":[]},{"name":"filesystem.write","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_fs.pia","hash":"sha256:6f5656d45de901b58b93091f6fb337b6029dbfcce56e0e78bcc5765c699e2d66"},{"kind":"function","name":"exists","extern":null,"type_signature":"(str) -> bool","return_type":{"kind":"bool"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"path","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":["fs"],"caller_required_cap":["fs"],"module_cap_ceiling":["fs"],"effects":["fs"],"caller_required_effect":["fs"],"effect_module_ceiling":["fs"],"privileges":[{"name":"filesystem.read","params":[]}],"caller_required_privileges":[{"name":"filesystem.read","params":[]}],"module_privilege_ceiling":[{"name":"filesystem.read","params":[]},{"name":"filesystem.write","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_fs.pia","hash":"sha256:6f5656d45de901b58b93091f6fb337b6029dbfcce56e0e78bcc5765c699e2d66"},{"kind":"function","name":"fs_error_text","extern":null,"type_signature":"(std_fs::FsError) -> str","return_type":{"kind":"str"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"error","type":{"kind":"named","name":"std_fs::FsError","args":[]},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":["fs"],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fs"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[{"name":"filesystem.read","params":[]},{"name":"filesystem.write","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_fs.pia","hash":"sha256:6f5656d45de901b58b93091f6fb337b6029dbfcce56e0e78bcc5765c699e2d66"},{"kind":"function","name":"is_dir","extern":null,"type_signature":"(str) -> bool","return_type":{"kind":"bool"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"path","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":["fs"],"caller_required_cap":["fs"],"module_cap_ceiling":["fs"],"effects":["fs"],"caller_required_effect":["fs"],"effect_module_ceiling":["fs"],"privileges":[{"name":"filesystem.read","params":[]}],"caller_required_privileges":[{"name":"filesystem.read","params":[]}],"module_privilege_ceiling":[{"name":"filesystem.read","params":[]},{"name":"filesystem.write","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_fs.pia","hash":"sha256:6f5656d45de901b58b93091f6fb337b6029dbfcce56e0e78bcc5765c699e2d66"},{"kind":"function","name":"list_dir","extern":null,"type_signature":"(str) -> result[list[str], std_fs::FsError]","return_type":{"kind":"result","ok":{"kind":"list","element":{"kind":"str"}},"error":{"kind":"named","name":"std_fs::FsError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"path","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":["fs"],"caller_required_cap":["fs"],"module_cap_ceiling":["fs"],"effects":["fs"],"caller_required_effect":["fs"],"effect_module_ceiling":["fs"],"privileges":[{"name":"filesystem.read","params":[]}],"caller_required_privileges":[{"name":"filesystem.read","params":[]}],"module_privilege_ceiling":[{"name":"filesystem.read","params":[]},{"name":"filesystem.write","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_fs.pia","hash":"sha256:6f5656d45de901b58b93091f6fb337b6029dbfcce56e0e78bcc5765c699e2d66"},{"kind":"function","name":"make_dir","extern":null,"type_signature":"(str) -> result[unit, std_fs::FsError]","return_type":{"kind":"result","ok":{"kind":"unit"},"error":{"kind":"named","name":"std_fs::FsError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"path","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":["fs"],"caller_required_cap":["fs"],"module_cap_ceiling":["fs"],"effects":["fs"],"caller_required_effect":["fs"],"effect_module_ceiling":["fs"],"privileges":[{"name":"filesystem.write","params":[]}],"caller_required_privileges":[{"name":"filesystem.write","params":[]}],"module_privilege_ceiling":[{"name":"filesystem.read","params":[]},{"name":"filesystem.write","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_fs.pia","hash":"sha256:6f5656d45de901b58b93091f6fb337b6029dbfcce56e0e78bcc5765c699e2d66"},{"kind":"function","name":"read_bytes","extern":null,"type_signature":"(str) -> result[bytes, std_fs::FsError]","return_type":{"kind":"result","ok":{"kind":"bytes"},"error":{"kind":"named","name":"std_fs::FsError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"path","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":["fs"],"caller_required_cap":["fs"],"module_cap_ceiling":["fs"],"effects":["fs"],"caller_required_effect":["fs"],"effect_module_ceiling":["fs"],"privileges":[{"name":"filesystem.read","params":[]}],"caller_required_privileges":[{"name":"filesystem.read","params":[]}],"module_privilege_ceiling":[{"name":"filesystem.read","params":[]},{"name":"filesystem.write","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_fs.pia","hash":"sha256:6f5656d45de901b58b93091f6fb337b6029dbfcce56e0e78bcc5765c699e2d66"},{"kind":"function","name":"read_chunks","extern":null,"type_signature":"(str, int) -> result[list[str], std_fs::FsError]","return_type":{"kind":"result","ok":{"kind":"list","element":{"kind":"str"}},"error":{"kind":"named","name":"std_fs::FsError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"path","type":{"kind":"str"},"has_default":false,"default":null},{"name":"chunk_size","type":{"kind":"int"},"has_default":false,"default":null}],"required_cap":["fs"],"caller_required_cap":["fs"],"module_cap_ceiling":["fs"],"effects":["fs"],"caller_required_effect":["fs"],"effect_module_ceiling":["fs"],"privileges":[{"name":"filesystem.read","params":[]}],"caller_required_privileges":[{"name":"filesystem.read","params":[]}],"module_privilege_ceiling":[{"name":"filesystem.read","params":[]},{"name":"filesystem.write","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_fs.pia","hash":"sha256:6f5656d45de901b58b93091f6fb337b6029dbfcce56e0e78bcc5765c699e2d66"},{"kind":"function","name":"read_file","extern":null,"type_signature":"(str) -> result[str, std_fs::FsError]","return_type":{"kind":"result","ok":{"kind":"str"},"error":{"kind":"named","name":"std_fs::FsError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"path","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":["fs"],"caller_required_cap":["fs"],"module_cap_ceiling":["fs"],"effects":["fs"],"caller_required_effect":["fs"],"effect_module_ceiling":["fs"],"privileges":[{"name":"filesystem.read","params":[]}],"caller_required_privileges":[{"name":"filesystem.read","params":[]}],"module_privilege_ceiling":[{"name":"filesystem.read","params":[]},{"name":"filesystem.write","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_fs.pia","hash":"sha256:6f5656d45de901b58b93091f6fb337b6029dbfcce56e0e78bcc5765c699e2d66"},{"kind":"function","name":"read_file_safe","extern":null,"type_signature":"(FilePathSafe) -> result[str, std_fs::FsError]","return_type":{"kind":"result","ok":{"kind":"str"},"error":{"kind":"named","name":"std_fs::FsError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"path","type":{"kind":"named","name":"FilePathSafe","args":[]},"has_default":false,"default":null}],"required_cap":["fs"],"caller_required_cap":["fs"],"module_cap_ceiling":["fs"],"effects":["fs"],"caller_required_effect":["fs"],"effect_module_ceiling":["fs"],"privileges":[{"name":"filesystem.read","params":[]}],"caller_required_privileges":[{"name":"filesystem.read","params":[]}],"module_privilege_ceiling":[{"name":"filesystem.read","params":[]},{"name":"filesystem.write","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_fs.pia","hash":"sha256:6f5656d45de901b58b93091f6fb337b6029dbfcce56e0e78bcc5765c699e2d66"},{"kind":"function","name":"read_file_secret","extern":null,"type_signature":"(str) -> result[Secret[str], std_fs::FsError]","return_type":{"kind":"result","ok":{"kind":"named","name":"Secret","args":[{"kind":"str"}]},"error":{"kind":"named","name":"std_fs::FsError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"path","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":["fs"],"caller_required_cap":["fs"],"module_cap_ceiling":["fs"],"effects":["fs"],"caller_required_effect":["fs"],"effect_module_ceiling":["fs"],"privileges":[{"name":"filesystem.read","params":[]}],"caller_required_privileges":[{"name":"filesystem.read","params":[]}],"module_privilege_ceiling":[{"name":"filesystem.read","params":[]},{"name":"filesystem.write","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_fs.pia","hash":"sha256:6f5656d45de901b58b93091f6fb337b6029dbfcce56e0e78bcc5765c699e2d66"},{"kind":"function","name":"remove","extern":null,"type_signature":"(str) -> result[unit, std_fs::FsError]","return_type":{"kind":"result","ok":{"kind":"unit"},"error":{"kind":"named","name":"std_fs::FsError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"path","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":["fs"],"caller_required_cap":["fs"],"module_cap_ceiling":["fs"],"effects":["fs"],"caller_required_effect":["fs"],"effect_module_ceiling":["fs"],"privileges":[{"name":"filesystem.write","params":[]}],"caller_required_privileges":[{"name":"filesystem.write","params":[]}],"module_privilege_ceiling":[{"name":"filesystem.read","params":[]},{"name":"filesystem.write","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_fs.pia","hash":"sha256:6f5656d45de901b58b93091f6fb337b6029dbfcce56e0e78bcc5765c699e2d66"},{"kind":"function","name":"rename","extern":null,"type_signature":"(str, str) -> result[unit, std_fs::FsError]","return_type":{"kind":"result","ok":{"kind":"unit"},"error":{"kind":"named","name":"std_fs::FsError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"from_path","type":{"kind":"str"},"has_default":false,"default":null},{"name":"to_path","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":["fs"],"caller_required_cap":["fs"],"module_cap_ceiling":["fs"],"effects":["fs"],"caller_required_effect":["fs"],"effect_module_ceiling":["fs"],"privileges":[{"name":"filesystem.write","params":[]}],"caller_required_privileges":[{"name":"filesystem.write","params":[]}],"module_privilege_ceiling":[{"name":"filesystem.read","params":[]},{"name":"filesystem.write","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_fs.pia","hash":"sha256:6f5656d45de901b58b93091f6fb337b6029dbfcce56e0e78bcc5765c699e2d66"},{"kind":"function","name":"stat","extern":null,"type_signature":"(str) -> result[std_fs::FileInfo, std_fs::FsError]","return_type":{"kind":"result","ok":{"kind":"named","name":"std_fs::FileInfo","args":[]},"error":{"kind":"named","name":"std_fs::FsError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"path","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":["fs"],"caller_required_cap":["fs"],"module_cap_ceiling":["fs"],"effects":["fs"],"caller_required_effect":["fs"],"effect_module_ceiling":["fs"],"privileges":[{"name":"filesystem.read","params":[]}],"caller_required_privileges":[{"name":"filesystem.read","params":[]}],"module_privilege_ceiling":[{"name":"filesystem.read","params":[]},{"name":"filesystem.write","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_fs.pia","hash":"sha256:6f5656d45de901b58b93091f6fb337b6029dbfcce56e0e78bcc5765c699e2d66"},{"kind":"function","name":"write_file","extern":null,"type_signature":"(str, str) -> result[unit, std_fs::FsError]","return_type":{"kind":"result","ok":{"kind":"unit"},"error":{"kind":"named","name":"std_fs::FsError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"path","type":{"kind":"str"},"has_default":false,"default":null},{"name":"content","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":["fs"],"caller_required_cap":["fs"],"module_cap_ceiling":["fs"],"effects":["fs"],"caller_required_effect":["fs"],"effect_module_ceiling":["fs"],"privileges":[{"name":"filesystem.write","params":[]}],"caller_required_privileges":[{"name":"filesystem.write","params":[]}],"module_privilege_ceiling":[{"name":"filesystem.read","params":[]},{"name":"filesystem.write","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_fs.pia","hash":"sha256:6f5656d45de901b58b93091f6fb337b6029dbfcce56e0e78bcc5765c699e2d66"},{"kind":"function","name":"write_file_safe","extern":null,"type_signature":"(FilePathSafe, str) -> result[unit, std_fs::FsError]","return_type":{"kind":"result","ok":{"kind":"unit"},"error":{"kind":"named","name":"std_fs::FsError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"path","type":{"kind":"named","name":"FilePathSafe","args":[]},"has_default":false,"default":null},{"name":"content","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":["fs"],"caller_required_cap":["fs"],"module_cap_ceiling":["fs"],"effects":["fs"],"caller_required_effect":["fs"],"effect_module_ceiling":["fs"],"privileges":[{"name":"filesystem.write","params":[]}],"caller_required_privileges":[{"name":"filesystem.write","params":[]}],"module_privilege_ceiling":[{"name":"filesystem.read","params":[]},{"name":"filesystem.write","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_fs.pia","hash":"sha256:6f5656d45de901b58b93091f6fb337b6029dbfcce56e0e78bcc5765c699e2d66"},{"kind":"record","name":"FileInfo","type_signature":"FileInfo","type_params":[],"type_param_constraints":[],"linear":false,"derive":[],"fields":[{"name":"size","type":{"kind":"int"},"exposed":true,"has_default":false,"default":null},{"name":"is_dir","type":{"kind":"bool"},"exposed":true,"has_default":false,"default":null},{"name":"modified_unix_ms","type":{"kind":"int"},"exposed":true,"has_default":false,"default":null}],"constructors":[{"name":"FileInfo","params":[{"name":"size","type":{"kind":"int"},"has_default":false,"default":null},{"name":"is_dir","type":{"kind":"bool"},"has_default":false,"default":null},{"name":"modified_unix_ms","type":{"kind":"int"},"has_default":false,"default":null}],"exposed":true}],"origin":"stdlib/std_fs.pia","hash":"sha256:6f5656d45de901b58b93091f6fb337b6029dbfcce56e0e78bcc5765c699e2d66"}],"dependencies":["std_fs::FileInfo","std_fs::FsError"],"expose_list":["read_file","write_file","read_file_secret","read_file_safe","write_file_safe","read_chunks","FileInfo","FsError","NotFound","PermissionDenied","IsDirectory","NotDirectory","AlreadyExists","DirectoryNotEmpty","InvalidPath","Other","fs_error_text","exists","is_dir","list_dir","make_dir","remove","rename","append","read_bytes","stat"],"confirm":[]}
```
