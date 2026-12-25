# std_net_tls

Checked Pia contract for `stdlib/std_net_tls.pia`.

## _tls_send_all

```pia
(std_net_tls::TlsSocket, str) -> result[int, std_net_socket::NetError]
```

## tls_accept

```pia
(std_net_tls::TlsListener) -> result[std_net_tls::TlsSocket, std_net_socket::NetError]
```

Accept one TLS connection (handshake included).

## tls_close

```pia
(std_net_tls::TlsSocket) -> result[unit, std_net_socket::NetError]
```

Close a TLS connection.

## tls_connect_verified

```pia
(str, int) -> result[std_net_tls::TlsSocket, std_net_socket::NetError]
```

No unauthenticated TLS client is exposed: the only client connect
verifies the peer against the system default CA store (chain +
hostname). (The former `tls_connect`, which skipped verification,
was removed — unauthenticated encryption to a named host is a
silent MITM.)
TLS connect verifying the peer against the system CA store and hostname.

## tls_listen

```pia
(int, str, str) -> result[std_net_tls::TlsListener, std_net_socket::NetError]
```

TLS listener on port with PEM cert/key file paths.

## tls_listener_close

```pia
(std_net_tls::TlsListener) -> result[unit, std_net_socket::NetError]
```

Close a TLS listener.

## tls_recv

```pia
(std_net_tls::TlsSocket, int) -> result[str, std_net_socket::NetError]
```

Receive up to max_bytes over TLS; Ok("") means EOF.

## tls_recv_all

```pia
(std_net_tls::TlsSocket) -> result[str, std_net_socket::NetError]
```

Receive over TLS until EOF (64 MiB cap).

## tls_send

```pia
(std_net_tls::TlsSocket, str) -> result[int, std_net_socket::NetError]
```

Send all bytes over TLS (loops over partial sends).

## TlsListener

```pia
TlsListener
```

Opaque TLS listening socket handle.

## TlsSocket

```pia
TlsSocket
```

Opaque TLS connection handle.

## Contract

```json
{"schema_version":"0.1","module":{"name":"std_net_tls","version":"0.1.0","origin":"stdlib/std_net_tls.pia","package":null,"hash":"sha256:6e7d2f057b81f928190c4c5db400cba6fe7d839e6a4e57933cc6acfae96e8c91","provenance_signature":null,"trust_root":null,"allowlist":[],"policy":{"no_expose_all":false,"no_expose_all_in_release":false,"require_trusted_imports":false,"no_ambient_capabilities":false,"no_dynamic_eval":false,"extra":[]}},"module_cap_ceiling":["net"],"module_effects":["fail","net"],"module_privileges":[{"name":"net.tls","params":[]}],"trust":[],"exposed_items":[{"kind":"function","name":"_tls_send_all","extern":null,"type_signature":"(std_net_tls::TlsSocket, str) -> result[int, std_net_socket::NetError]","return_type":{"kind":"result","ok":{"kind":"int"},"error":{"kind":"named","name":"std_net_socket::NetError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"socket","type":{"kind":"named","name":"std_net_tls::TlsSocket","args":[]},"has_default":false,"default":null},{"name":"data","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":["net"],"caller_required_cap":["net"],"module_cap_ceiling":["net"],"effects":["net"],"caller_required_effect":["net"],"effect_module_ceiling":["fail","net"],"privileges":[{"name":"net.tls","params":[]}],"caller_required_privileges":[{"name":"net.tls","params":[]}],"module_privilege_ceiling":[{"name":"net.tls","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_net_tls.pia","hash":"sha256:6e7d2f057b81f928190c4c5db400cba6fe7d839e6a4e57933cc6acfae96e8c91"},{"kind":"function","name":"tls_accept","extern":null,"type_signature":"(std_net_tls::TlsListener) -> result[std_net_tls::TlsSocket, std_net_socket::NetError]","return_type":{"kind":"result","ok":{"kind":"named","name":"std_net_tls::TlsSocket","args":[]},"error":{"kind":"named","name":"std_net_socket::NetError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"listener","type":{"kind":"named","name":"std_net_tls::TlsListener","args":[]},"has_default":false,"default":null}],"required_cap":["net"],"caller_required_cap":["net"],"module_cap_ceiling":["net"],"effects":["net"],"caller_required_effect":["net"],"effect_module_ceiling":["fail","net"],"privileges":[{"name":"net.tls","params":[]}],"caller_required_privileges":[{"name":"net.tls","params":[]}],"module_privilege_ceiling":[{"name":"net.tls","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_net_tls.pia","hash":"sha256:6e7d2f057b81f928190c4c5db400cba6fe7d839e6a4e57933cc6acfae96e8c91"},{"kind":"function","name":"tls_close","extern":null,"type_signature":"(std_net_tls::TlsSocket) -> result[unit, std_net_socket::NetError]","return_type":{"kind":"result","ok":{"kind":"unit"},"error":{"kind":"named","name":"std_net_socket::NetError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"socket","type":{"kind":"named","name":"std_net_tls::TlsSocket","args":[]},"has_default":false,"default":null}],"required_cap":["net"],"caller_required_cap":["net"],"module_cap_ceiling":["net"],"effects":["net"],"caller_required_effect":["net"],"effect_module_ceiling":["fail","net"],"privileges":[{"name":"net.tls","params":[]}],"caller_required_privileges":[{"name":"net.tls","params":[]}],"module_privilege_ceiling":[{"name":"net.tls","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_net_tls.pia","hash":"sha256:6e7d2f057b81f928190c4c5db400cba6fe7d839e6a4e57933cc6acfae96e8c91"},{"kind":"function","name":"tls_connect_verified","extern":null,"type_signature":"(str, int) -> result[std_net_tls::TlsSocket, std_net_socket::NetError]","return_type":{"kind":"result","ok":{"kind":"named","name":"std_net_tls::TlsSocket","args":[]},"error":{"kind":"named","name":"std_net_socket::NetError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"host","type":{"kind":"str"},"has_default":false,"default":null},{"name":"port","type":{"kind":"int"},"has_default":false,"default":null}],"required_cap":["net"],"caller_required_cap":["net"],"module_cap_ceiling":["net"],"effects":["net"],"caller_required_effect":["net"],"effect_module_ceiling":["fail","net"],"privileges":[{"name":"net.tls","params":[]}],"caller_required_privileges":[{"name":"net.tls","params":[]}],"module_privilege_ceiling":[{"name":"net.tls","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_net_tls.pia","hash":"sha256:6e7d2f057b81f928190c4c5db400cba6fe7d839e6a4e57933cc6acfae96e8c91"},{"kind":"function","name":"tls_listen","extern":null,"type_signature":"(int, str, str) -> result[std_net_tls::TlsListener, std_net_socket::NetError]","return_type":{"kind":"result","ok":{"kind":"named","name":"std_net_tls::TlsListener","args":[]},"error":{"kind":"named","name":"std_net_socket::NetError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"port","type":{"kind":"int"},"has_default":false,"default":null},{"name":"cert_path","type":{"kind":"str"},"has_default":false,"default":null},{"name":"key_path","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":["net"],"caller_required_cap":["net"],"module_cap_ceiling":["net"],"effects":["net"],"caller_required_effect":["net"],"effect_module_ceiling":["fail","net"],"privileges":[{"name":"net.tls","params":[]}],"caller_required_privileges":[{"name":"net.tls","params":[]}],"module_privilege_ceiling":[{"name":"net.tls","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_net_tls.pia","hash":"sha256:6e7d2f057b81f928190c4c5db400cba6fe7d839e6a4e57933cc6acfae96e8c91"},{"kind":"function","name":"tls_listener_close","extern":null,"type_signature":"(std_net_tls::TlsListener) -> result[unit, std_net_socket::NetError]","return_type":{"kind":"result","ok":{"kind":"unit"},"error":{"kind":"named","name":"std_net_socket::NetError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"listener","type":{"kind":"named","name":"std_net_tls::TlsListener","args":[]},"has_default":false,"default":null}],"required_cap":["net"],"caller_required_cap":["net"],"module_cap_ceiling":["net"],"effects":["net"],"caller_required_effect":["net"],"effect_module_ceiling":["fail","net"],"privileges":[{"name":"net.tls","params":[]}],"caller_required_privileges":[{"name":"net.tls","params":[]}],"module_privilege_ceiling":[{"name":"net.tls","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_net_tls.pia","hash":"sha256:6e7d2f057b81f928190c4c5db400cba6fe7d839e6a4e57933cc6acfae96e8c91"},{"kind":"function","name":"tls_recv","extern":null,"type_signature":"(std_net_tls::TlsSocket, int) -> result[str, std_net_socket::NetError]","return_type":{"kind":"result","ok":{"kind":"str"},"error":{"kind":"named","name":"std_net_socket::NetError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"socket","type":{"kind":"named","name":"std_net_tls::TlsSocket","args":[]},"has_default":false,"default":null},{"name":"max_bytes","type":{"kind":"int"},"has_default":false,"default":null}],"required_cap":["net"],"caller_required_cap":["net"],"module_cap_ceiling":["net"],"effects":["net"],"caller_required_effect":["net"],"effect_module_ceiling":["fail","net"],"privileges":[{"name":"net.tls","params":[]}],"caller_required_privileges":[{"name":"net.tls","params":[]}],"module_privilege_ceiling":[{"name":"net.tls","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_net_tls.pia","hash":"sha256:6e7d2f057b81f928190c4c5db400cba6fe7d839e6a4e57933cc6acfae96e8c91"},{"kind":"function","name":"tls_recv_all","extern":null,"type_signature":"(std_net_tls::TlsSocket) -> result[str, std_net_socket::NetError]","return_type":{"kind":"result","ok":{"kind":"str"},"error":{"kind":"named","name":"std_net_socket::NetError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"socket","type":{"kind":"named","name":"std_net_tls::TlsSocket","args":[]},"has_default":false,"default":null}],"required_cap":["net"],"caller_required_cap":["net"],"module_cap_ceiling":["net"],"effects":["net"],"caller_required_effect":["net"],"effect_module_ceiling":["fail","net"],"privileges":[{"name":"net.tls","params":[]}],"caller_required_privileges":[{"name":"net.tls","params":[]}],"module_privilege_ceiling":[{"name":"net.tls","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_net_tls.pia","hash":"sha256:6e7d2f057b81f928190c4c5db400cba6fe7d839e6a4e57933cc6acfae96e8c91"},{"kind":"function","name":"tls_send","extern":null,"type_signature":"(std_net_tls::TlsSocket, str) -> result[int, std_net_socket::NetError]","return_type":{"kind":"result","ok":{"kind":"int"},"error":{"kind":"named","name":"std_net_socket::NetError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"socket","type":{"kind":"named","name":"std_net_tls::TlsSocket","args":[]},"has_default":false,"default":null},{"name":"data","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":["net"],"caller_required_cap":["net"],"module_cap_ceiling":["net"],"effects":["net"],"caller_required_effect":["net"],"effect_module_ceiling":["fail","net"],"privileges":[{"name":"net.tls","params":[]}],"caller_required_privileges":[{"name":"net.tls","params":[]}],"module_privilege_ceiling":[{"name":"net.tls","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_net_tls.pia","hash":"sha256:6e7d2f057b81f928190c4c5db400cba6fe7d839e6a4e57933cc6acfae96e8c91"},{"kind":"opaque","name":"TlsListener","type_signature":"TlsListener","type_params":[],"type_param_constraints":[],"linear":false,"derive":[],"fields":[],"constructors":[],"origin":"stdlib/std_net_tls.pia","hash":"sha256:6e7d2f057b81f928190c4c5db400cba6fe7d839e6a4e57933cc6acfae96e8c91"},{"kind":"opaque","name":"TlsSocket","type_signature":"TlsSocket","type_params":[],"type_param_constraints":[],"linear":false,"derive":[],"fields":[],"constructors":[],"origin":"stdlib/std_net_tls.pia","hash":"sha256:6e7d2f057b81f928190c4c5db400cba6fe7d839e6a4e57933cc6acfae96e8c91"}],"dependencies":["std_net_socket::NetError","std_net_tls::TlsListener","std_net_tls::TlsSocket"],"expose_list":["TlsSocket","TlsListener","tls_connect_verified","tls_send","tls_recv","tls_recv_all","tls_close","tls_listen","tls_accept","tls_listener_close","_tls_send_all"],"confirm":[]}
```
