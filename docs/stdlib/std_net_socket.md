# std_net_socket

Checked Pia contract for `stdlib/std_net_socket.pia`.

## NetError

```pia
NetError
```

Typed network errors (ADR 0007 section 2). Runtime primitives
report stable messages (strerror / fixed strings); the
classifier maps them to variants and keeps the rest in Other.

## _map_net_error

```pia
(result[T, str]) -> result[T, std_net_socket::NetError]
```

## _net_error

```pia
(str) -> std_net_socket::NetError
```

## _tcp_send_all

```pia
(std_net_socket::Socket, str) -> result[int, std_net_socket::NetError]
```

Server-side request reading is transport-generic over a recv
closure: http_serve passes a closure over __tcp_recv, https_serve
over __tls_recv. The handles are opaque, so there is no shared
raw-fd helper to unify them through any more.

## local_port

```pia
(std_net_socket::Socket) -> result[int, std_net_socket::NetError]
```

Bound local port of a socket (useful after listening on port 0).

## net_error_text

```pia
(std_net_socket::NetError) -> str
```

Canonical message for a NetError (Other passes the runtime message through).

## poll_readable

```pia
(list[std_net_socket::Socket], int) -> result[list[std_net_socket::Socket], std_net_socket::NetError]
```

Wait until any of `sockets` is readable (or timeout_ms elapses;
0 = immediate check), returning the ready subset. This is the
readiness primitive for hand-written nonblocking loops; the
generated `select` statement itself covers channels/futures.
Subset of sockets readable within timeout_ms (0 = immediate check), in input order.

## set_timeout

```pia
(std_net_socket::Socket, int) -> result[unit, std_net_socket::NetError]
```

Set socket send/receive timeout in ms (0 disables the default timeout).

## tcp_accept

```pia
(std_net_socket::Socket) -> result[std_net_socket::Socket, std_net_socket::NetError]
```

Accept one connection on a listening socket.

## tcp_close

```pia
(std_net_socket::Socket) -> result[unit, std_net_socket::NetError]
```

Close a socket (closed/foreign handles are Err(InvalidSocket)).

## tcp_connect

```pia
(str, int) -> result[std_net_socket::Socket, std_net_socket::NetError]
```

Connect a TCP socket to host:port (30s connect timeout).

## tcp_connect_public

```pia
(str, int) -> result[std_net_socket::Socket, std_net_socket::NetError]
```

Connect like tcp_connect, but only to public (globally routable)
resolved addresses: hosts resolving to loopback/private/link-local
or documentation ranges are refused. This is the connect path for
trust_url-validated URLs, closing DNS-rebinding escapes where an
allowlisted hostname resolves to an internal address.

## tcp_listen

```pia
(str, int) -> result[std_net_socket::Socket, std_net_socket::NetError]
```

Listen on host:port (port 0 picks an ephemeral port; see local_port).

## tcp_recv

```pia
(std_net_socket::Socket, int) -> result[str, std_net_socket::NetError]
```

Receive up to max_bytes; Ok("") means the peer closed.

## tcp_recv_all

```pia
(std_net_socket::Socket) -> result[str, std_net_socket::NetError]
```

Receive until the peer closes (64 MiB cap).

## tcp_send

```pia
(std_net_socket::Socket, str) -> result[int, std_net_socket::NetError]
```

Send all bytes (loops over partial sends); Ok(bytes sent).

## udp_bind

```pia
(int) -> result[std_net_socket::Socket, std_net_socket::NetError]
```

Bind a UDP socket (port 0 picks an ephemeral port).

## udp_close

```pia
(std_net_socket::Socket) -> result[unit, std_net_socket::NetError]
```

Close a UDP socket.

## udp_recv_from

```pia
(std_net_socket::Socket, int) -> result[(str, str, int), std_net_socket::NetError]
```

Receive one datagram as (data, host, port), truncated to max_bytes.

## udp_send_to

```pia
(std_net_socket::Socket, str, int, str) -> result[int, std_net_socket::NetError]
```

Send one datagram; Ok(bytes sent).

## Socket

```pia
Socket
```

Opaque handles: values come only from the gated primitives
below (re-typed in the checker, ADR 0007 section 4); user code
cannot forge a socket by naming a raw descriptor.
Opaque TCP/UDP socket handle minted by the gated primitives.

## Contract

```json
{"schema_version":"0.1","module":{"name":"std_net_socket","version":"0.1.0","origin":"stdlib/std_net_socket.pia","package":null,"hash":"sha256:26aaaf5e125b4ed41ab9ea15e752aef2d6a72be6b8abae8484ca3f1711d40d0e","provenance_signature":null,"trust_root":null,"allowlist":[],"policy":{"no_expose_all":false,"no_expose_all_in_release":false,"require_trusted_imports":false,"no_ambient_capabilities":false,"no_dynamic_eval":false,"extra":[]}},"module_cap_ceiling":["net"],"module_effects":["fail","net"],"module_privileges":[{"name":"net.accept","params":[]},{"name":"net.close","params":[]},{"name":"net.connect","params":[]},{"name":"net.listen","params":[]},{"name":"net.local_port","params":[]},{"name":"net.recv","params":[]},{"name":"net.send","params":[]},{"name":"net.timeout","params":[]},{"name":"net.udp","params":[]}],"trust":[],"exposed_items":[{"kind":"enum","name":"NetError","type_signature":"NetError","type_params":[],"type_param_constraints":[],"linear":false,"derive":["show","eq"],"fields":[],"constructors":[{"name":"InvalidSocket","params":[],"exposed":true},{"name":"ConnectionRefused","params":[],"exposed":true},{"name":"ConnectionClosed","params":[],"exposed":true},{"name":"HostNotAllowed","params":[],"exposed":true},{"name":"InvalidUrl","params":[],"exposed":true},{"name":"InvalidRequest","params":[],"exposed":true},{"name":"MalformedHttp","params":[],"exposed":true},{"name":"TooLarge","params":[],"exposed":true},{"name":"TruncatedBody","params":[],"exposed":true},{"name":"Timeout","params":[],"exposed":true},{"name":"Other","params":[{"name":"message","type":{"kind":"str"}}],"exposed":true}],"origin":"stdlib/std_net_socket.pia","hash":"sha256:26aaaf5e125b4ed41ab9ea15e752aef2d6a72be6b8abae8484ca3f1711d40d0e"},{"kind":"function","name":"_map_net_error","extern":null,"type_signature":"(result[T, str]) -> result[T, std_net_socket::NetError]","return_type":{"kind":"result","ok":{"kind":"var","name":"T"},"error":{"kind":"named","name":"std_net_socket::NetError","args":[]}},"type_params":["T"],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"value","type":{"kind":"result","ok":{"kind":"var","name":"T"},"error":{"kind":"str"}},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":["net"],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail","net"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[{"name":"net.accept","params":[]},{"name":"net.close","params":[]},{"name":"net.connect","params":[]},{"name":"net.listen","params":[]},{"name":"net.local_port","params":[]},{"name":"net.recv","params":[]},{"name":"net.send","params":[]},{"name":"net.timeout","params":[]},{"name":"net.udp","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_net_socket.pia","hash":"sha256:26aaaf5e125b4ed41ab9ea15e752aef2d6a72be6b8abae8484ca3f1711d40d0e"},{"kind":"function","name":"_net_error","extern":null,"type_signature":"(str) -> std_net_socket::NetError","return_type":{"kind":"named","name":"std_net_socket::NetError","args":[]},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"message","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":["net"],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail","net"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[{"name":"net.accept","params":[]},{"name":"net.close","params":[]},{"name":"net.connect","params":[]},{"name":"net.listen","params":[]},{"name":"net.local_port","params":[]},{"name":"net.recv","params":[]},{"name":"net.send","params":[]},{"name":"net.timeout","params":[]},{"name":"net.udp","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_net_socket.pia","hash":"sha256:26aaaf5e125b4ed41ab9ea15e752aef2d6a72be6b8abae8484ca3f1711d40d0e"},{"kind":"function","name":"_tcp_send_all","extern":null,"type_signature":"(std_net_socket::Socket, str) -> result[int, std_net_socket::NetError]","return_type":{"kind":"result","ok":{"kind":"int"},"error":{"kind":"named","name":"std_net_socket::NetError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"socket","type":{"kind":"named","name":"std_net_socket::Socket","args":[]},"has_default":false,"default":null},{"name":"data","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":["net"],"caller_required_cap":["net"],"module_cap_ceiling":["net"],"effects":["net"],"caller_required_effect":["net"],"effect_module_ceiling":["fail","net"],"privileges":[{"name":"net.send","params":[]}],"caller_required_privileges":[{"name":"net.send","params":[]}],"module_privilege_ceiling":[{"name":"net.accept","params":[]},{"name":"net.close","params":[]},{"name":"net.connect","params":[]},{"name":"net.listen","params":[]},{"name":"net.local_port","params":[]},{"name":"net.recv","params":[]},{"name":"net.send","params":[]},{"name":"net.timeout","params":[]},{"name":"net.udp","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_net_socket.pia","hash":"sha256:26aaaf5e125b4ed41ab9ea15e752aef2d6a72be6b8abae8484ca3f1711d40d0e"},{"kind":"function","name":"local_port","extern":null,"type_signature":"(std_net_socket::Socket) -> result[int, std_net_socket::NetError]","return_type":{"kind":"result","ok":{"kind":"int"},"error":{"kind":"named","name":"std_net_socket::NetError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"socket","type":{"kind":"named","name":"std_net_socket::Socket","args":[]},"has_default":false,"default":null}],"required_cap":["net"],"caller_required_cap":["net"],"module_cap_ceiling":["net"],"effects":["net"],"caller_required_effect":["net"],"effect_module_ceiling":["fail","net"],"privileges":[{"name":"net.local_port","params":[]}],"caller_required_privileges":[{"name":"net.local_port","params":[]}],"module_privilege_ceiling":[{"name":"net.accept","params":[]},{"name":"net.close","params":[]},{"name":"net.connect","params":[]},{"name":"net.listen","params":[]},{"name":"net.local_port","params":[]},{"name":"net.recv","params":[]},{"name":"net.send","params":[]},{"name":"net.timeout","params":[]},{"name":"net.udp","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_net_socket.pia","hash":"sha256:26aaaf5e125b4ed41ab9ea15e752aef2d6a72be6b8abae8484ca3f1711d40d0e"},{"kind":"function","name":"net_error_text","extern":null,"type_signature":"(std_net_socket::NetError) -> str","return_type":{"kind":"str"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"error","type":{"kind":"named","name":"std_net_socket::NetError","args":[]},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":["net"],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail","net"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[{"name":"net.accept","params":[]},{"name":"net.close","params":[]},{"name":"net.connect","params":[]},{"name":"net.listen","params":[]},{"name":"net.local_port","params":[]},{"name":"net.recv","params":[]},{"name":"net.send","params":[]},{"name":"net.timeout","params":[]},{"name":"net.udp","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_net_socket.pia","hash":"sha256:26aaaf5e125b4ed41ab9ea15e752aef2d6a72be6b8abae8484ca3f1711d40d0e"},{"kind":"function","name":"poll_readable","extern":null,"type_signature":"(list[std_net_socket::Socket], int) -> result[list[std_net_socket::Socket], std_net_socket::NetError]","return_type":{"kind":"result","ok":{"kind":"list","element":{"kind":"named","name":"std_net_socket::Socket","args":[]}},"error":{"kind":"named","name":"std_net_socket::NetError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"sockets","type":{"kind":"list","element":{"kind":"named","name":"std_net_socket::Socket","args":[]}},"has_default":false,"default":null},{"name":"timeout_ms","type":{"kind":"int"},"has_default":false,"default":null}],"required_cap":["net"],"caller_required_cap":["net"],"module_cap_ceiling":["net"],"effects":["net"],"caller_required_effect":["net"],"effect_module_ceiling":["fail","net"],"privileges":[{"name":"net.timeout","params":[]}],"caller_required_privileges":[{"name":"net.timeout","params":[]}],"module_privilege_ceiling":[{"name":"net.accept","params":[]},{"name":"net.close","params":[]},{"name":"net.connect","params":[]},{"name":"net.listen","params":[]},{"name":"net.local_port","params":[]},{"name":"net.recv","params":[]},{"name":"net.send","params":[]},{"name":"net.timeout","params":[]},{"name":"net.udp","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_net_socket.pia","hash":"sha256:26aaaf5e125b4ed41ab9ea15e752aef2d6a72be6b8abae8484ca3f1711d40d0e"},{"kind":"function","name":"set_timeout","extern":null,"type_signature":"(std_net_socket::Socket, int) -> result[unit, std_net_socket::NetError]","return_type":{"kind":"result","ok":{"kind":"unit"},"error":{"kind":"named","name":"std_net_socket::NetError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"socket","type":{"kind":"named","name":"std_net_socket::Socket","args":[]},"has_default":false,"default":null},{"name":"milliseconds","type":{"kind":"int"},"has_default":false,"default":null}],"required_cap":["net"],"caller_required_cap":["net"],"module_cap_ceiling":["net"],"effects":["net"],"caller_required_effect":["net"],"effect_module_ceiling":["fail","net"],"privileges":[{"name":"net.timeout","params":[]}],"caller_required_privileges":[{"name":"net.timeout","params":[]}],"module_privilege_ceiling":[{"name":"net.accept","params":[]},{"name":"net.close","params":[]},{"name":"net.connect","params":[]},{"name":"net.listen","params":[]},{"name":"net.local_port","params":[]},{"name":"net.recv","params":[]},{"name":"net.send","params":[]},{"name":"net.timeout","params":[]},{"name":"net.udp","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_net_socket.pia","hash":"sha256:26aaaf5e125b4ed41ab9ea15e752aef2d6a72be6b8abae8484ca3f1711d40d0e"},{"kind":"function","name":"tcp_accept","extern":null,"type_signature":"(std_net_socket::Socket) -> result[std_net_socket::Socket, std_net_socket::NetError]","return_type":{"kind":"result","ok":{"kind":"named","name":"std_net_socket::Socket","args":[]},"error":{"kind":"named","name":"std_net_socket::NetError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"listener","type":{"kind":"named","name":"std_net_socket::Socket","args":[]},"has_default":false,"default":null}],"required_cap":["net"],"caller_required_cap":["net"],"module_cap_ceiling":["net"],"effects":["net"],"caller_required_effect":["net"],"effect_module_ceiling":["fail","net"],"privileges":[{"name":"net.accept","params":[]}],"caller_required_privileges":[{"name":"net.accept","params":[]}],"module_privilege_ceiling":[{"name":"net.accept","params":[]},{"name":"net.close","params":[]},{"name":"net.connect","params":[]},{"name":"net.listen","params":[]},{"name":"net.local_port","params":[]},{"name":"net.recv","params":[]},{"name":"net.send","params":[]},{"name":"net.timeout","params":[]},{"name":"net.udp","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_net_socket.pia","hash":"sha256:26aaaf5e125b4ed41ab9ea15e752aef2d6a72be6b8abae8484ca3f1711d40d0e"},{"kind":"function","name":"tcp_close","extern":null,"type_signature":"(std_net_socket::Socket) -> result[unit, std_net_socket::NetError]","return_type":{"kind":"result","ok":{"kind":"unit"},"error":{"kind":"named","name":"std_net_socket::NetError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"socket","type":{"kind":"named","name":"std_net_socket::Socket","args":[]},"has_default":false,"default":null}],"required_cap":["net"],"caller_required_cap":["net"],"module_cap_ceiling":["net"],"effects":["net"],"caller_required_effect":["net"],"effect_module_ceiling":["fail","net"],"privileges":[{"name":"net.close","params":[]}],"caller_required_privileges":[{"name":"net.close","params":[]}],"module_privilege_ceiling":[{"name":"net.accept","params":[]},{"name":"net.close","params":[]},{"name":"net.connect","params":[]},{"name":"net.listen","params":[]},{"name":"net.local_port","params":[]},{"name":"net.recv","params":[]},{"name":"net.send","params":[]},{"name":"net.timeout","params":[]},{"name":"net.udp","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_net_socket.pia","hash":"sha256:26aaaf5e125b4ed41ab9ea15e752aef2d6a72be6b8abae8484ca3f1711d40d0e"},{"kind":"function","name":"tcp_connect","extern":null,"type_signature":"(str, int) -> result[std_net_socket::Socket, std_net_socket::NetError]","return_type":{"kind":"result","ok":{"kind":"named","name":"std_net_socket::Socket","args":[]},"error":{"kind":"named","name":"std_net_socket::NetError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"host","type":{"kind":"str"},"has_default":false,"default":null},{"name":"port","type":{"kind":"int"},"has_default":false,"default":null}],"required_cap":["net"],"caller_required_cap":["net"],"module_cap_ceiling":["net"],"effects":["net"],"caller_required_effect":["net"],"effect_module_ceiling":["fail","net"],"privileges":[{"name":"net.connect","params":[]}],"caller_required_privileges":[{"name":"net.connect","params":[]}],"module_privilege_ceiling":[{"name":"net.accept","params":[]},{"name":"net.close","params":[]},{"name":"net.connect","params":[]},{"name":"net.listen","params":[]},{"name":"net.local_port","params":[]},{"name":"net.recv","params":[]},{"name":"net.send","params":[]},{"name":"net.timeout","params":[]},{"name":"net.udp","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_net_socket.pia","hash":"sha256:26aaaf5e125b4ed41ab9ea15e752aef2d6a72be6b8abae8484ca3f1711d40d0e"},{"kind":"function","name":"tcp_connect_public","extern":null,"type_signature":"(str, int) -> result[std_net_socket::Socket, std_net_socket::NetError]","return_type":{"kind":"result","ok":{"kind":"named","name":"std_net_socket::Socket","args":[]},"error":{"kind":"named","name":"std_net_socket::NetError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"host","type":{"kind":"str"},"has_default":false,"default":null},{"name":"port","type":{"kind":"int"},"has_default":false,"default":null}],"required_cap":["net"],"caller_required_cap":["net"],"module_cap_ceiling":["net"],"effects":["net"],"caller_required_effect":["net"],"effect_module_ceiling":["fail","net"],"privileges":[{"name":"net.connect","params":[]}],"caller_required_privileges":[{"name":"net.connect","params":[]}],"module_privilege_ceiling":[{"name":"net.accept","params":[]},{"name":"net.close","params":[]},{"name":"net.connect","params":[]},{"name":"net.listen","params":[]},{"name":"net.local_port","params":[]},{"name":"net.recv","params":[]},{"name":"net.send","params":[]},{"name":"net.timeout","params":[]},{"name":"net.udp","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_net_socket.pia","hash":"sha256:26aaaf5e125b4ed41ab9ea15e752aef2d6a72be6b8abae8484ca3f1711d40d0e"},{"kind":"function","name":"tcp_listen","extern":null,"type_signature":"(str, int) -> result[std_net_socket::Socket, std_net_socket::NetError]","return_type":{"kind":"result","ok":{"kind":"named","name":"std_net_socket::Socket","args":[]},"error":{"kind":"named","name":"std_net_socket::NetError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"host","type":{"kind":"str"},"has_default":false,"default":null},{"name":"port","type":{"kind":"int"},"has_default":false,"default":null}],"required_cap":["net"],"caller_required_cap":["net"],"module_cap_ceiling":["net"],"effects":["net"],"caller_required_effect":["net"],"effect_module_ceiling":["fail","net"],"privileges":[{"name":"net.listen","params":[]}],"caller_required_privileges":[{"name":"net.listen","params":[]}],"module_privilege_ceiling":[{"name":"net.accept","params":[]},{"name":"net.close","params":[]},{"name":"net.connect","params":[]},{"name":"net.listen","params":[]},{"name":"net.local_port","params":[]},{"name":"net.recv","params":[]},{"name":"net.send","params":[]},{"name":"net.timeout","params":[]},{"name":"net.udp","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_net_socket.pia","hash":"sha256:26aaaf5e125b4ed41ab9ea15e752aef2d6a72be6b8abae8484ca3f1711d40d0e"},{"kind":"function","name":"tcp_recv","extern":null,"type_signature":"(std_net_socket::Socket, int) -> result[str, std_net_socket::NetError]","return_type":{"kind":"result","ok":{"kind":"str"},"error":{"kind":"named","name":"std_net_socket::NetError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"socket","type":{"kind":"named","name":"std_net_socket::Socket","args":[]},"has_default":false,"default":null},{"name":"max_bytes","type":{"kind":"int"},"has_default":false,"default":null}],"required_cap":["net"],"caller_required_cap":["net"],"module_cap_ceiling":["net"],"effects":["net"],"caller_required_effect":["net"],"effect_module_ceiling":["fail","net"],"privileges":[{"name":"net.recv","params":[]}],"caller_required_privileges":[{"name":"net.recv","params":[]}],"module_privilege_ceiling":[{"name":"net.accept","params":[]},{"name":"net.close","params":[]},{"name":"net.connect","params":[]},{"name":"net.listen","params":[]},{"name":"net.local_port","params":[]},{"name":"net.recv","params":[]},{"name":"net.send","params":[]},{"name":"net.timeout","params":[]},{"name":"net.udp","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_net_socket.pia","hash":"sha256:26aaaf5e125b4ed41ab9ea15e752aef2d6a72be6b8abae8484ca3f1711d40d0e"},{"kind":"function","name":"tcp_recv_all","extern":null,"type_signature":"(std_net_socket::Socket) -> result[str, std_net_socket::NetError]","return_type":{"kind":"result","ok":{"kind":"str"},"error":{"kind":"named","name":"std_net_socket::NetError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"socket","type":{"kind":"named","name":"std_net_socket::Socket","args":[]},"has_default":false,"default":null}],"required_cap":["net"],"caller_required_cap":["net"],"module_cap_ceiling":["net"],"effects":["net"],"caller_required_effect":["net"],"effect_module_ceiling":["fail","net"],"privileges":[{"name":"net.recv","params":[]}],"caller_required_privileges":[{"name":"net.recv","params":[]}],"module_privilege_ceiling":[{"name":"net.accept","params":[]},{"name":"net.close","params":[]},{"name":"net.connect","params":[]},{"name":"net.listen","params":[]},{"name":"net.local_port","params":[]},{"name":"net.recv","params":[]},{"name":"net.send","params":[]},{"name":"net.timeout","params":[]},{"name":"net.udp","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_net_socket.pia","hash":"sha256:26aaaf5e125b4ed41ab9ea15e752aef2d6a72be6b8abae8484ca3f1711d40d0e"},{"kind":"function","name":"tcp_send","extern":null,"type_signature":"(std_net_socket::Socket, str) -> result[int, std_net_socket::NetError]","return_type":{"kind":"result","ok":{"kind":"int"},"error":{"kind":"named","name":"std_net_socket::NetError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"socket","type":{"kind":"named","name":"std_net_socket::Socket","args":[]},"has_default":false,"default":null},{"name":"data","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":["net"],"caller_required_cap":["net"],"module_cap_ceiling":["net"],"effects":["net"],"caller_required_effect":["net"],"effect_module_ceiling":["fail","net"],"privileges":[{"name":"net.send","params":[]}],"caller_required_privileges":[{"name":"net.send","params":[]}],"module_privilege_ceiling":[{"name":"net.accept","params":[]},{"name":"net.close","params":[]},{"name":"net.connect","params":[]},{"name":"net.listen","params":[]},{"name":"net.local_port","params":[]},{"name":"net.recv","params":[]},{"name":"net.send","params":[]},{"name":"net.timeout","params":[]},{"name":"net.udp","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_net_socket.pia","hash":"sha256:26aaaf5e125b4ed41ab9ea15e752aef2d6a72be6b8abae8484ca3f1711d40d0e"},{"kind":"function","name":"udp_bind","extern":null,"type_signature":"(int) -> result[std_net_socket::Socket, std_net_socket::NetError]","return_type":{"kind":"result","ok":{"kind":"named","name":"std_net_socket::Socket","args":[]},"error":{"kind":"named","name":"std_net_socket::NetError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"port","type":{"kind":"int"},"has_default":false,"default":null}],"required_cap":["net"],"caller_required_cap":["net"],"module_cap_ceiling":["net"],"effects":["net"],"caller_required_effect":["net"],"effect_module_ceiling":["fail","net"],"privileges":[{"name":"net.udp","params":[]}],"caller_required_privileges":[{"name":"net.udp","params":[]}],"module_privilege_ceiling":[{"name":"net.accept","params":[]},{"name":"net.close","params":[]},{"name":"net.connect","params":[]},{"name":"net.listen","params":[]},{"name":"net.local_port","params":[]},{"name":"net.recv","params":[]},{"name":"net.send","params":[]},{"name":"net.timeout","params":[]},{"name":"net.udp","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_net_socket.pia","hash":"sha256:26aaaf5e125b4ed41ab9ea15e752aef2d6a72be6b8abae8484ca3f1711d40d0e"},{"kind":"function","name":"udp_close","extern":null,"type_signature":"(std_net_socket::Socket) -> result[unit, std_net_socket::NetError]","return_type":{"kind":"result","ok":{"kind":"unit"},"error":{"kind":"named","name":"std_net_socket::NetError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"socket","type":{"kind":"named","name":"std_net_socket::Socket","args":[]},"has_default":false,"default":null}],"required_cap":["net"],"caller_required_cap":["net"],"module_cap_ceiling":["net"],"effects":["net"],"caller_required_effect":["net"],"effect_module_ceiling":["fail","net"],"privileges":[{"name":"net.udp","params":[]}],"caller_required_privileges":[{"name":"net.udp","params":[]}],"module_privilege_ceiling":[{"name":"net.accept","params":[]},{"name":"net.close","params":[]},{"name":"net.connect","params":[]},{"name":"net.listen","params":[]},{"name":"net.local_port","params":[]},{"name":"net.recv","params":[]},{"name":"net.send","params":[]},{"name":"net.timeout","params":[]},{"name":"net.udp","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_net_socket.pia","hash":"sha256:26aaaf5e125b4ed41ab9ea15e752aef2d6a72be6b8abae8484ca3f1711d40d0e"},{"kind":"function","name":"udp_recv_from","extern":null,"type_signature":"(std_net_socket::Socket, int) -> result[(str, str, int), std_net_socket::NetError]","return_type":{"kind":"result","ok":{"kind":"tuple","items":[{"kind":"str"},{"kind":"str"},{"kind":"int"}]},"error":{"kind":"named","name":"std_net_socket::NetError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"socket","type":{"kind":"named","name":"std_net_socket::Socket","args":[]},"has_default":false,"default":null},{"name":"max_bytes","type":{"kind":"int"},"has_default":false,"default":null}],"required_cap":["net"],"caller_required_cap":["net"],"module_cap_ceiling":["net"],"effects":["net"],"caller_required_effect":["net"],"effect_module_ceiling":["fail","net"],"privileges":[{"name":"net.udp","params":[]}],"caller_required_privileges":[{"name":"net.udp","params":[]}],"module_privilege_ceiling":[{"name":"net.accept","params":[]},{"name":"net.close","params":[]},{"name":"net.connect","params":[]},{"name":"net.listen","params":[]},{"name":"net.local_port","params":[]},{"name":"net.recv","params":[]},{"name":"net.send","params":[]},{"name":"net.timeout","params":[]},{"name":"net.udp","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_net_socket.pia","hash":"sha256:26aaaf5e125b4ed41ab9ea15e752aef2d6a72be6b8abae8484ca3f1711d40d0e"},{"kind":"function","name":"udp_send_to","extern":null,"type_signature":"(std_net_socket::Socket, str, int, str) -> result[int, std_net_socket::NetError]","return_type":{"kind":"result","ok":{"kind":"int"},"error":{"kind":"named","name":"std_net_socket::NetError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"socket","type":{"kind":"named","name":"std_net_socket::Socket","args":[]},"has_default":false,"default":null},{"name":"host","type":{"kind":"str"},"has_default":false,"default":null},{"name":"port","type":{"kind":"int"},"has_default":false,"default":null},{"name":"data","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":["net"],"caller_required_cap":["net"],"module_cap_ceiling":["net"],"effects":["net"],"caller_required_effect":["net"],"effect_module_ceiling":["fail","net"],"privileges":[{"name":"net.udp","params":[]}],"caller_required_privileges":[{"name":"net.udp","params":[]}],"module_privilege_ceiling":[{"name":"net.accept","params":[]},{"name":"net.close","params":[]},{"name":"net.connect","params":[]},{"name":"net.listen","params":[]},{"name":"net.local_port","params":[]},{"name":"net.recv","params":[]},{"name":"net.send","params":[]},{"name":"net.timeout","params":[]},{"name":"net.udp","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_net_socket.pia","hash":"sha256:26aaaf5e125b4ed41ab9ea15e752aef2d6a72be6b8abae8484ca3f1711d40d0e"},{"kind":"opaque","name":"Socket","type_signature":"Socket","type_params":[],"type_param_constraints":[],"linear":false,"derive":[],"fields":[],"constructors":[],"origin":"stdlib/std_net_socket.pia","hash":"sha256:26aaaf5e125b4ed41ab9ea15e752aef2d6a72be6b8abae8484ca3f1711d40d0e"}],"dependencies":["std_net_socket::NetError","std_net_socket::Socket"],"expose_list":["Socket","NetError","InvalidSocket","ConnectionRefused","ConnectionClosed","HostNotAllowed","InvalidUrl","InvalidRequest","MalformedHttp","TooLarge","TruncatedBody","Timeout","Other","net_error_text","tcp_connect","tcp_connect_public","tcp_listen","tcp_accept","tcp_send","tcp_recv","tcp_recv_all","tcp_close","local_port","udp_bind","udp_send_to","udp_recv_from","udp_close","set_timeout","poll_readable","_map_net_error","_net_error","_tcp_send_all"],"confirm":[]}
```
