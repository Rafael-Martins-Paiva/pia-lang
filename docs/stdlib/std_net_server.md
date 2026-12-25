# std_net_server

Checked Pia contract for `stdlib/std_net_server.pia`.

## http_dispatch

```pia
(std_net_server::HttpRoutes, std_net_http::HttpRequest) -> std_net_http::HttpResponse
```

Route a request to its handler; 404 HttpResponse when nothing matches.

## http_route

```pia
(str, str) -> std_net_server::HttpRoute
```

One route entry: HTTP method (or '*') and path ('*' suffix = prefix match).

## http_routes

```pia
(list[std_net_server::HttpRoute], list[(std_net_http::HttpRequest) -> std_net_http::HttpResponse]) -> std_net_server::HttpRoutes
```

Pair routes with handlers (panics when the counts differ).

## http_serve

```pia
(str, int, (std_net_http::HttpRequest) -> std_net_http::HttpResponse) -> result[unit, std_net_socket::NetError]
```

Blocking HTTP/1.1 server loop: accept one request at a time,
dispatch to `handler`, respond with `Connection: close`, and
close the client socket. Malformed requests get a 500 response
and serving continues; an accept failure stops the loop and is
returned as Err. Request bodies are framed by Content-Length
or chunked Transfer-Encoding (64 MiB cap, matching the client).

## http_serve_routes

```pia
(str, int, std_net_server::HttpRoutes) -> result[unit, std_net_socket::NetError]
```

http_serve with route-table dispatch.

## https_serve

```pia
(int, str, str, (std_net_http::HttpRequest) -> std_net_http::HttpResponse) -> result[unit, std_net_socket::NetError]
```

HTTPS counterpart of http_serve: same request/response handling
over TLS connections (certificate and key are filesystem paths
in PEM form, loaded by the runtime's TLS context).

## HttpRoute

```pia
HttpRoute
```

One route entry: HTTP method (or '*') and path ('*' suffix is a prefix match).

## HttpRoutes

```pia
HttpRoutes
```

Route table paired with handlers (build with http_routes).

## Contract

```json
{"schema_version":"0.1","module":{"name":"std_net_server","version":"0.1.0","origin":"stdlib/std_net_server.pia","package":null,"hash":"sha256:abfb79992e685d1867cbbb2dbc7da5a3df8f9f517c7d318cb21595558bead710","provenance_signature":null,"trust_root":null,"allowlist":[],"policy":{"no_expose_all":false,"no_expose_all_in_release":false,"require_trusted_imports":false,"no_ambient_capabilities":false,"no_dynamic_eval":false,"extra":[]}},"module_cap_ceiling":["net"],"module_effects":["fail","net"],"module_privileges":[{"name":"net.accept","params":[]},{"name":"net.close","params":[]},{"name":"net.listen","params":[]},{"name":"net.recv","params":[]},{"name":"net.send","params":[]},{"name":"net.tls","params":[]}],"trust":[],"exposed_items":[{"kind":"function","name":"http_dispatch","extern":null,"type_signature":"(std_net_server::HttpRoutes, std_net_http::HttpRequest) -> std_net_http::HttpResponse","return_type":{"kind":"named","name":"std_net_http::HttpResponse","args":[]},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"routes","type":{"kind":"named","name":"std_net_server::HttpRoutes","args":[]},"has_default":false,"default":null},{"name":"request","type":{"kind":"named","name":"std_net_http::HttpRequest","args":[]},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":["net"],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail","net"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[{"name":"net.accept","params":[]},{"name":"net.close","params":[]},{"name":"net.listen","params":[]},{"name":"net.recv","params":[]},{"name":"net.send","params":[]},{"name":"net.tls","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_net_server.pia","hash":"sha256:abfb79992e685d1867cbbb2dbc7da5a3df8f9f517c7d318cb21595558bead710"},{"kind":"function","name":"http_route","extern":null,"type_signature":"(str, str) -> std_net_server::HttpRoute","return_type":{"kind":"named","name":"std_net_server::HttpRoute","args":[]},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"method","type":{"kind":"str"},"has_default":false,"default":null},{"name":"path","type":{"kind":"str"},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":["net"],"effects":[],"caller_required_effect":[],"effect_module_ceiling":["fail","net"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[{"name":"net.accept","params":[]},{"name":"net.close","params":[]},{"name":"net.listen","params":[]},{"name":"net.recv","params":[]},{"name":"net.send","params":[]},{"name":"net.tls","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_net_server.pia","hash":"sha256:abfb79992e685d1867cbbb2dbc7da5a3df8f9f517c7d318cb21595558bead710"},{"kind":"function","name":"http_routes","extern":null,"type_signature":"(list[std_net_server::HttpRoute], list[(std_net_http::HttpRequest) -> std_net_http::HttpResponse]) -> std_net_server::HttpRoutes","return_type":{"kind":"named","name":"std_net_server::HttpRoutes","args":[]},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"routes","type":{"kind":"list","element":{"kind":"named","name":"std_net_server::HttpRoute","args":[]}},"has_default":false,"default":null},{"name":"handlers","type":{"kind":"list","element":{"kind":"fun","params":[{"kind":"named","name":"std_net_http::HttpRequest","args":[]}],"return":{"kind":"named","name":"std_net_http::HttpResponse","args":[]}}},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":["net"],"effects":["fail"],"caller_required_effect":["fail"],"effect_module_ceiling":["fail","net"],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[{"name":"net.accept","params":[]},{"name":"net.close","params":[]},{"name":"net.listen","params":[]},{"name":"net.recv","params":[]},{"name":"net.send","params":[]},{"name":"net.tls","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_net_server.pia","hash":"sha256:abfb79992e685d1867cbbb2dbc7da5a3df8f9f517c7d318cb21595558bead710"},{"kind":"function","name":"http_serve","extern":null,"type_signature":"(str, int, (std_net_http::HttpRequest) -> std_net_http::HttpResponse) -> result[unit, std_net_socket::NetError]","return_type":{"kind":"result","ok":{"kind":"unit"},"error":{"kind":"named","name":"std_net_socket::NetError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"host","type":{"kind":"str"},"has_default":false,"default":null},{"name":"port","type":{"kind":"int"},"has_default":false,"default":null},{"name":"handler","type":{"kind":"fun","params":[{"kind":"named","name":"std_net_http::HttpRequest","args":[]}],"return":{"kind":"named","name":"std_net_http::HttpResponse","args":[]}},"has_default":false,"default":null}],"required_cap":["net"],"caller_required_cap":["net"],"module_cap_ceiling":["net"],"effects":["fail","net"],"caller_required_effect":["fail","net"],"effect_module_ceiling":["fail","net"],"privileges":[{"name":"net.accept","params":[]},{"name":"net.close","params":[]},{"name":"net.listen","params":[]},{"name":"net.recv","params":[]},{"name":"net.send","params":[]},{"name":"net.tls","params":[]}],"caller_required_privileges":[{"name":"net.accept","params":[]},{"name":"net.close","params":[]},{"name":"net.listen","params":[]},{"name":"net.recv","params":[]},{"name":"net.send","params":[]},{"name":"net.tls","params":[]}],"module_privilege_ceiling":[{"name":"net.accept","params":[]},{"name":"net.close","params":[]},{"name":"net.listen","params":[]},{"name":"net.recv","params":[]},{"name":"net.send","params":[]},{"name":"net.tls","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_net_server.pia","hash":"sha256:abfb79992e685d1867cbbb2dbc7da5a3df8f9f517c7d318cb21595558bead710"},{"kind":"function","name":"http_serve_routes","extern":null,"type_signature":"(str, int, std_net_server::HttpRoutes) -> result[unit, std_net_socket::NetError]","return_type":{"kind":"result","ok":{"kind":"unit"},"error":{"kind":"named","name":"std_net_socket::NetError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"host","type":{"kind":"str"},"has_default":false,"default":null},{"name":"port","type":{"kind":"int"},"has_default":false,"default":null},{"name":"routes","type":{"kind":"named","name":"std_net_server::HttpRoutes","args":[]},"has_default":false,"default":null}],"required_cap":["net"],"caller_required_cap":["net"],"module_cap_ceiling":["net"],"effects":["fail","net"],"caller_required_effect":["fail","net"],"effect_module_ceiling":["fail","net"],"privileges":[{"name":"net.accept","params":[]},{"name":"net.close","params":[]},{"name":"net.listen","params":[]},{"name":"net.recv","params":[]},{"name":"net.send","params":[]},{"name":"net.tls","params":[]}],"caller_required_privileges":[{"name":"net.accept","params":[]},{"name":"net.close","params":[]},{"name":"net.listen","params":[]},{"name":"net.recv","params":[]},{"name":"net.send","params":[]},{"name":"net.tls","params":[]}],"module_privilege_ceiling":[{"name":"net.accept","params":[]},{"name":"net.close","params":[]},{"name":"net.listen","params":[]},{"name":"net.recv","params":[]},{"name":"net.send","params":[]},{"name":"net.tls","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_net_server.pia","hash":"sha256:abfb79992e685d1867cbbb2dbc7da5a3df8f9f517c7d318cb21595558bead710"},{"kind":"function","name":"https_serve","extern":null,"type_signature":"(int, str, str, (std_net_http::HttpRequest) -> std_net_http::HttpResponse) -> result[unit, std_net_socket::NetError]","return_type":{"kind":"result","ok":{"kind":"unit"},"error":{"kind":"named","name":"std_net_socket::NetError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"port","type":{"kind":"int"},"has_default":false,"default":null},{"name":"cert_path","type":{"kind":"str"},"has_default":false,"default":null},{"name":"key_path","type":{"kind":"str"},"has_default":false,"default":null},{"name":"handler","type":{"kind":"fun","params":[{"kind":"named","name":"std_net_http::HttpRequest","args":[]}],"return":{"kind":"named","name":"std_net_http::HttpResponse","args":[]}},"has_default":false,"default":null}],"required_cap":["net"],"caller_required_cap":["net"],"module_cap_ceiling":["net"],"effects":["fail","net"],"caller_required_effect":["fail","net"],"effect_module_ceiling":["fail","net"],"privileges":[{"name":"net.recv","params":[]},{"name":"net.send","params":[]},{"name":"net.tls","params":[]}],"caller_required_privileges":[{"name":"net.recv","params":[]},{"name":"net.send","params":[]},{"name":"net.tls","params":[]}],"module_privilege_ceiling":[{"name":"net.accept","params":[]},{"name":"net.close","params":[]},{"name":"net.listen","params":[]},{"name":"net.recv","params":[]},{"name":"net.send","params":[]},{"name":"net.tls","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_net_server.pia","hash":"sha256:abfb79992e685d1867cbbb2dbc7da5a3df8f9f517c7d318cb21595558bead710"},{"kind":"record","name":"HttpRoute","type_signature":"HttpRoute","type_params":[],"type_param_constraints":[],"linear":false,"derive":[],"fields":[{"name":"method","type":{"kind":"str"},"exposed":true,"has_default":false,"default":null},{"name":"path","type":{"kind":"str"},"exposed":true,"has_default":false,"default":null}],"constructors":[{"name":"HttpRoute","params":[{"name":"method","type":{"kind":"str"},"has_default":false,"default":null},{"name":"path","type":{"kind":"str"},"has_default":false,"default":null}],"exposed":true}],"origin":"stdlib/std_net_server.pia","hash":"sha256:abfb79992e685d1867cbbb2dbc7da5a3df8f9f517c7d318cb21595558bead710"},{"kind":"record","name":"HttpRoutes","type_signature":"HttpRoutes","type_params":[],"type_param_constraints":[],"linear":false,"derive":[],"fields":[{"name":"routes","type":{"kind":"list","element":{"kind":"named","name":"std_net_server::HttpRoute","args":[]}},"exposed":true,"has_default":false,"default":null},{"name":"handlers","type":{"kind":"list","element":{"kind":"fun","params":[{"kind":"named","name":"std_net_http::HttpRequest","args":[]}],"return":{"kind":"named","name":"std_net_http::HttpResponse","args":[]}}},"exposed":true,"has_default":false,"default":null}],"constructors":[{"name":"HttpRoutes","params":[{"name":"routes","type":{"kind":"list","element":{"kind":"named","name":"std_net_server::HttpRoute","args":[]}},"has_default":false,"default":null},{"name":"handlers","type":{"kind":"list","element":{"kind":"fun","params":[{"kind":"named","name":"std_net_http::HttpRequest","args":[]}],"return":{"kind":"named","name":"std_net_http::HttpResponse","args":[]}}},"has_default":false,"default":null}],"exposed":true}],"origin":"stdlib/std_net_server.pia","hash":"sha256:abfb79992e685d1867cbbb2dbc7da5a3df8f9f517c7d318cb21595558bead710"}],"dependencies":["std_net_http::HttpRequest","std_net_http::HttpResponse","std_net_server::HttpRoute","std_net_server::HttpRoutes","std_net_socket::NetError"],"expose_list":["HttpRoute","HttpRoutes","http_route","http_routes","http_dispatch","http_serve_routes","http_serve","https_serve"],"confirm":[]}
```
