module Diagnostic = Pia.Diagnostic
module Source_file = Pia.Source_file
module Span = Pia.Span
open Harness

let snippet_options =
  { Pia.Driver.default_options with Pia__Check_session.strict = false }

let test_rejections () =
  expect_error "unknown function" "E_TYPE_UNKNOWN"
    "def main() -> unit:\n    missing(1)";
  expect_error "closure duplicate parameter" "E_TYPE_PARAM"
    "def main() -> unit:\n    let f = fn(x: int, x: int): x\n    unit";
  expect_error "closure result type conflict" "E_TYPE_MISMATCH"
    "def main() -> unit:\n\
    \    let f = fn(x: int) -> int:\n\
    \        return \"x\"\n\
    \    unit";
  expect_error "closure call type conflict" "E_TYPE_MISMATCH"
    "from std_io import print\n\n\
     def main() -> unit:\n\
    \    let f = fn(x: int): x + 1\n\
    \    print(f(\"x\"))";
  expect_error "generic body cannot constrain type parameter" "E_TYPE_MISMATCH"
    "def id[T](value: T) -> T:\n    return 1";
  expect_error "generic call type conflict" "E_TYPE_MISMATCH"
    "from std_io import print\n\n\
     def choose[T](left: T, right: T) -> T:\n\
    \    return left\n\n\
     def main() -> unit:\n\
    \    print(choose(1, \"x\"))";
  expect_error "duplicate type parameter" "E_TYPE_PARAM"
    "def id[T, T](value: T) -> T:\n    return value";
  expect_error "try handler type" "E_TYPE_MISMATCH"
    "exception E\n\n\
     def f() -> int:\n\
    \    return try:\n\
    \        raise E\n\
    \    case E:\n\
    \        \"x\"";
  expect_error "unknown exception constructor" "E_MATCH_PATTERN_CONSTRUCTOR"
    "exception E\n\n\
     def f() -> unit:\n\
    \    try:\n\
    \        raise E\n\
    \    case Missing:\n\
    \        unit";
  expect_error "list element immutable" "E_MUTABILITY"
    "def main() -> unit:\n    let xs = [1]\n    xs[0] = 2";
  expect_error "list element type" "E_TYPE_MISMATCH"
    "def main() -> unit:\n    let mut xs = [1]\n    xs[0] = \"x\"";
  expect_error "recursive type alias rejected" "E_TYPE_ALIAS_CYCLE"
    "type A = A\n\ndef main() -> unit:\n    unit";
  expect_error "or-pattern variable mismatch rejected" "E_MATCH_PATTERN_VARS"
    "def f(x: option[int]) -> int:\n\
    \    match x:\n\
    \        case Some(value) | None:\n\
    \            return 1";
  expect_error "field assignment immutable" "E_MUTABILITY"
    "record R:\n    x: int\n\ndef f() -> unit:\n    let r = R(1)\n    r.x = 2";
  expect_error "field assignment type" "E_TYPE_MISMATCH"
    "record R:\n\
    \    x: int\n\n\
     def f() -> unit:\n\
    \    let mut r = R(1)\n\
    \    r.x = \"x\"";
  expect_error "unknown type" "E_TYPE_UNKNOWN"
    "def f(x: Nope) -> unit:\n    unit";
  expect_error "type mismatch" "E_TYPE_MISMATCH"
    "def main() -> int:\n    return \"x\"";
  expect_error "unknown field" "E_TYPE_FIELD_UNKNOWN"
    "record C:\n    x: int\n\ndef f(c: C) -> int:\n    return c.y";
  expect_error "non exhaustive match" "E_MATCH_NON_EXHAUSTIVE"
    "def f(x: bool) -> int:\n\
    \    match x:\n\
    \        case true:\n\
    \            return 1";
  expect_error "immutable assignment" "E_MUTABILITY"
    "def main() -> unit:\n    let x = 1\n    x = 2";
  expect_error "unknown expose" "E_EXPOSE_UNKNOWN"
    "#[expose(missing)]\n\ndef main() -> unit:\n    unit";
  expect_error "legacy colon attribute syntax" "E_PARSE_UNKNOWN_ATTRIBUTE"
    "#[expose: main]\n\ndef main() -> unit:\n    unit";
  expect_error "constructor arity" "E_MATCH_PATTERN_ARITY"
    "enum C:\n\
    \    A\n\
    \    B\n\n\
     def f(c: C) -> int:\n\
    \    match c:\n\
    \        case A(1):\n\
    \            return 1\n\
    \        case _:\n\
    \            return 2";
  expect_error "pure violation" "E_PURE_VIOLATION"
    "#[effect(pure)]\n\n\
     from std_io import print\n\n\
     def main() -> unit:\n\
    \    print(\"x\")";
  expect_error "cap outside module" "E_CAP_OUTSIDE_MODULE"
    "#[cap()]\n\n\
     from std_io import print\n\n\
     def main() -> unit:\n\
    \    with stdio: Stdio:\n\
    \        print(\"x\")";
  expect_error "cap missing caller" "E_CAP_MISSING_CALLER"
    "from std_io import print\n\n\
     def _placeholder() -> unit:\n\
    \    unit\n\n\
     #[cap(stdio)]\n\
     def inner() -> unit:\n\
    \    print(\"x\")\n\n\
     #[cap()]\n\
     def main() -> unit:\n\
    \    inner()";
  expect_error "secret public" "E_SECRET_PUBLIC"
    "from std_io import print\n\n\
     #[data(secret)]\n\
     API_KEY = \"x\"\n\n\
     def main() -> unit:\n\
    \    print(API_KEY)";
  expect_error "print requires std_io import" "E_TYPE_UNKNOWN"
    "def main() -> unit:\n    print(\"x\")";
  expect_error "internal __print primitive outside std_io" "E_TYPE_UNKNOWN"
    "def main() -> unit:\n    __print(\"x\")";
  expect_error "lexer attribute disambiguation" "E_LEX_UNTERMINATED_STRING"
    "from std_io import print\n\ndef main() -> unit:\n    print(f\"x={\")";
  check_ok "line comment" "def main() -> unit:\n    -- note\n    unit";
  check_ok "multiline comment"
    "def main() -> unit:\n    *- note\n    more *-\n    unit";
  check_ok "multiline comment inline" "def main() -> unit:\n    *- note *- unit";
  expect_error "unterminated multiline comment" "E_LEX_UNTERMINATED_COMMENT"
    "def main() -> unit:\n    *- note\n    unit";
  expect_error "hash is not a comment" "E_LEX_INVALID_CHAR"
    "# note\ndef main() -> unit:\n    unit";
  expect_error "malformed float exponent" "E_LEX_BAD_NUMBER"
    "def main() -> unit:\n    let x = 1e\n    unit";
  expect_error "malformed hex literal" "E_LEX_BAD_NUMBER"
    "def main() -> unit:\n    let x = 0x\n    unit";
  expect_error "malformed binary literal" "E_LEX_BAD_NUMBER"
    "def main() -> unit:\n    let x = 0b2\n    unit";
  check_ok "float exponent without fraction" "def f() -> float:\n    return 1e3";
  check_ok "hex and binary literals" "def f() -> int:\n    return 0xFF + 0b1010";
  check_ok "compound assignment operators"
    "def f() -> int:\n\
    \    let mut x = 1\n\
    \    x += 2\n\
    \    x <<= 3\n\
    \    x |= 1\n\
    \    return x";
  check_ok "bitwise and shift operators"
    "def f(a: int, b: int) -> int:\n    return (a & b) | (a ^ b) << 2 >> 1";
  check_ok "bitwise not" "def f(a: int) -> int:\n    return ~a";
  expect_error "bitwise requires int operands" "E_TYPE_MISMATCH"
    "def f() -> int:\n    return \"a\" & 1";
  check_ok "int float promotion in arithmetic"
    "def f(a: int, b: float) -> float:\n    return a * b - a + b / a";
  check_ok "int float promotion in comparisons"
    "def f(a: int, b: float) -> bool:\n    return a < b and a == b";
  expect_error "modulo still requires int operands" "E_TYPE_MISMATCH"
    "def f(a: int, b: float) -> int:\n    return a % b";
  expect_error "two live mutable references rejected" "E_BORROW"
    "def main() -> unit:\n\
    \    let mut n = 1\n\
    \    let a = &'a mut n\n\
    \    let b = &'a mut n\n\
    \    *a = *b";
  check_ok "to_array and array_to_list typing"
    "def f(a: list[int]) -> list[int]:\n    return array_to_list(to_array(a))";
  expect_error "to_array rejects non-list" "E_TYPE_MISMATCH"
    "def f(a: array[int]) -> array[int]:\n    return to_array(a)";
  check_ok "trailing comma in list literal"
    "def f() -> list[int]:\n    return [\n        1,\n        2,\n    ]";
  check_ok "trailing comma in map and set literals"
    "def f() -> int:\n\
    \    let m = {\n\
    \        \"a\": 1,\n\
    \    }\n\
    \    let s = set[\n\
    \        1,\n\
    \    ]\n\
    \    return m[\"a\"] + len(s)";
  check_ok "array_push typing"
    "def f(a: array[int]) -> array[int]:\n    return array_push(a, 1)";
  check_ok "array_reserve typing"
    "def f(a: array[str]) -> array[str]:\n    return array_reserve(a, 8)";
  expect_error "array_push rejects non-array" "E_TYPE_MISMATCH"
    "def f(a: list[int]) -> array[int]:\n    return array_push(a, 1)";
  check_ok "char literal has char type" "def f(c: char) -> char:\n    return c";
  check_ok "char literal patterns"
    "def f(c: char) -> int:\n\
    \    match c:\n\
    \        case 'a':\n\
    \            return 1\n\
    \        case _: \n\
    \            return 0";
  expect_error "empty char literal rejected" "E_LEX_BAD_CHAR"
    "def f() -> char:\n    return ''";
  expect_error "invalid char escape rejected" "E_LEX_BAD_CHAR"
    "def f() -> char:\n    return '\\q'";
  check_ok "sequential mutable references in disjoint scopes"
    "def main() -> unit:\n\
    \    let mut n = 1\n\
    \    if true:\n\
    \        let a = &'a mut n\n\
    \        *a = 2\n\
    \    let b = &'a mut n\n\
    \    *b = 3";
  check_ok "propagate option with ?"
    "def f(x: option[int]) -> option[int]:\n    let v = x?\n    return Some(v)";
  check_ok "propagate result with ?"
    "def f(x: result[int, str]) -> result[int, str]:\n\
    \    let v = x?\n\
    \    return Ok(v)";
  expect_error "propagate requires option or result" "E_TYPE_MISMATCH"
    "def f(x: int) -> option[int]:\n    return Some(x?)";
  expect_error "propagate option in int function rejected" "E_TYPE_MISMATCH"
    "def f(x: option[int]) -> int:\n    return x?";
  expect_error "propagate result in option function rejected" "E_TYPE_MISMATCH"
    "def f(x: result[int, str]) -> option[int]:\n\
    \    let v = x?\n\
    \    return Some(v)";
  expect_error "break outside loop rejected" "E_LOOP"
    "def main() -> unit:\n    break";
  expect_error "continue outside loop rejected" "E_LOOP"
    "def main() -> unit:\n    continue";
  expect_error "break inside closure in loop rejected" "E_LOOP"
    "def main() -> unit:\n\
    \    while true:\n\
    \        let f = fn() -> unit: break\n\
    \        f()\n\
    \        break";
  expect_error "break inside try finally rejected" "E_LOOP"
    "def main() -> unit:\n\
    \    while true:\n\
    \        try:\n\
    \            break\n\
    \        finally:\n\
    \            unit";
  expect_error "break inside select rejected" "E_LOOP"
    "def main() -> unit:\n\
    \    let ch: channel[int] = channel()\n\
    \    while true:\n\
    \        select:\n\
    \            case v = recv(ch):\n\
    \                break\n\
    \            case default:\n\
    \                break";
  expect_error "break inside spawn scope rejected" "E_LOOP"
    "def main() -> unit:\n\
    \    while true:\n\
    \        spawn_scope:\n\
    \            break";
  (* Regression: a cross-module type mismatch must anchor at the
     call site in the importing file, not at a coincidentally
     matching expression inside the library module (stale
     physical span keys + unrestored current_span). *)
  let span_source =
    "from std_crypto import pbkdf2_sha256\n\n\
     def main() -> unit:\n\
    \    assert pbkdf2_sha256(\"password\", \"salt\", 0, 32) == Err(\"invalid \
     iteration count\")"
  in
  match
    Pia.check_source ~source_name:"span_test.pia" ~contents:span_source
      ~options:snippet_options ()
  with
  | Ok () -> check "cross-module mismatch span at call site" false
  | Error diagnostics ->
      let at_call_site =
        List.exists
          (fun diagnostic ->
            match diagnostic.Diagnostic.span with
            | Some span ->
                span.Span.file = "span_test.pia" && span.Span.start_pos.line = 4
            | None -> false)
          diagnostics
      in
      check "cross-module mismatch span at call site" at_call_site;
      if not at_call_site then prerr_endline (Diagnostic.render_all diagnostics)

let test_cross_module () =
  let directory = Filename.temp_file "pia-modules" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let storage_path = Filename.concat directory "storage.pia" in
  let main_path = Filename.concat directory "main.pia" in
  let write_file path contents =
    let channel = open_out_bin path in
    Fun.protect
      ~finally:(fun () -> close_out_noerr channel)
      (fun () -> output_string channel contents)
  in
  write_file storage_path
    {pia|
#[expose(Config, public_read)]

record Config:
    host: str
    port: int = 443

def public_read(path: str) -> bytes:
    return b""

def _raw_read(path: str) -> bytes:
    return b""
|pia};
  let check_with options contents =
    Pia.check_source ~source_name:main_path ~contents ~options ()
  in
  let check_default contents = check_with snippet_options contents in
  (match
     check_default
       "from storage import _raw_read\n\ndef main() -> unit:\n    unit"
   with
  | Error diagnostics ->
      check "private import rejected"
        (List.exists
           (fun reported -> reported.Diagnostic.code = "E_IMPORT_UNEXPOSED")
           diagnostics)
  | Ok () -> check "private import rejected" false);
  let unseal = { snippet_options with unseal = [ "storage" ] } in
  (match
     check_with unseal
       "from std_io import print\n\n\
        from storage import _raw_read\n\n\
        def main() -> unit:\n\
       \    print(len(_raw_read(\"x\")))"
   with
  | Ok () -> check "explicit unseal opens import and call" true
  | Error diagnostics ->
      check "explicit unseal opens import and call" false;
      prerr_endline (Diagnostic.render_all diagnostics));
  (match
     check_default
       "from std_io import print\n\n\
        from storage import public_read as read\n\n\
        def main() -> unit:\n\
       \    print(len(read(\"x\")))"
   with
  | Ok () -> check "cross-module alias" true
  | Error diagnostics ->
      check "cross-module alias" false;
      prerr_endline (Diagnostic.render_all diagnostics));
  match
    check_default
      "from storage import Config\n\n\
       def make() -> Config:\n\
      \    return Config(host=1)"
  with
  | Error diagnostics ->
      check "cross-module field type checked"
        (List.exists
           (fun reported -> reported.Diagnostic.code = "E_TYPE_MISMATCH")
           diagnostics)
  | Ok () -> check "cross-module field type checked" false

let test_contract () =
  match
    Pia.contract_source ~source_name:"test.pia"
      ~contents:
        {pia|
#[expose(Config, make, version)]
#[cap(stdio)]
#[effect(stdio)]
#[trust(signed "release-key.pub", hash "sha256:98ade91ddee0ed3c675a08c4f4e9ca3cbaaf30efac34358be609267d8e032383")]
#[policy(no_dynamic_eval)]

record Config:
    host: str
    port: int = 443

def make(host: str) -> Config:
    return Config(host=host)

version = 1
|pia}
      ~options:snippet_options ()
  with
  | Error diagnostics ->
      check "contract generated" false;
      prerr_endline (Diagnostic.render_all diagnostics)
  | Ok rendered ->
      check "contract generated" true;
      check "contract includes schema"
        (string_contains rendered "\"schema_version\":\"0.1\"");
      check "contract includes exposed only"
        (string_contains rendered "\"name\":\"make\"");
      check "contract excludes internals"
        (not (string_contains rendered "_raw"));
      check "contract includes caps"
        (string_contains rendered "\"module_cap_ceiling\":[\"stdio\"]");
      check "contract includes effects"
        (string_contains rendered "\"effect_module_ceiling\":[\"stdio\"]");
      check "contract includes trust"
        (string_contains rendered "release-key.pub");
      check "contract includes hash" (string_contains rendered "sha256:");
      check "contract includes field defaults"
        (string_contains rendered "\"name\":\"port\"");
      check "contract includes has_default"
        (string_contains rendered "\"has_default\":true");
      check "contract includes policy"
        (string_contains rendered "no_dynamic_eval")

let test_c_backend () =
  let directory = Filename.temp_file "pia-test" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "pia_regression.pia" in
  let source =
    {pia|
#[expose(main)]

from std_io import print

def main() -> unit:
    let total = 1 + 2
    print(f"total={total}")
|pia}
  in
  match
    Pia.build_source ~source_name ~contents:source ~options:snippet_options ()
  with
  | Error diagnostics ->
      check "C backend builds" false;
      prerr_endline (Diagnostic.render_all diagnostics)
  | Ok artifact ->
      check "C backend builds" (Sys.file_exists artifact);
      let log_path = artifact ^ ".test.log" in
      let status =
        Sys.command
          (Filename.quote artifact ^ " > " ^ Filename.quote log_path ^ " 2>&1")
      in
      let output =
        let channel = open_in_bin log_path in
        Fun.protect
          ~finally:(fun () -> close_in_noerr channel)
          (fun () -> really_input_string channel (in_channel_length channel))
      in
      check "C backend runs" (status = 0);
      check_string "C backend output" "total=3\n" output

let test_tls_and_routes () =
  let directory = Filename.temp_file "pia-tls-routes" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let write path contents =
    let channel = open_out_bin path in
    Fun.protect
      ~finally:(fun () -> close_out_noerr channel)
      (fun () -> output_string channel contents)
  in
  let read_all path =
    let channel = open_in_bin path in
    Fun.protect
      ~finally:(fun () -> close_in_noerr channel)
      (fun () -> really_input_string channel (in_channel_length channel))
  in
  let run_program name source expected =
    let source_name = Filename.concat directory (name ^ ".pia") in
    write source_name source;
    match
      Pia.build_source ~source_name ~contents:source ~options:snippet_options ()
    with
    | Error diagnostics ->
        check (name ^ " builds") false;
        prerr_endline (Diagnostic.render_all diagnostics)
    | Ok artifact ->
        let log_path = artifact ^ ".test.log" in
        let status =
          Sys.command
            ("timeout 60 " ^ Filename.quote artifact ^ " > "
           ^ Filename.quote log_path ^ " 2>&1")
        in
        let output = read_all log_path in
        check (name ^ " runs") (status = 0);
        check_string (name ^ " output") expected output
  in
  (* HTTP routing over http_serve_routes. *)
  let routes_source =
    {pia|#[expose(main)]
#[privileges(net.tls, net.connect, net.listen, net.accept, net.send, net.recv, net.close, net.local_port, stdio.print, time.sleep)]

from std_io import print
from std_time import sleep_ms
from std_net import HttpRequest, HttpResponse, HttpRoutes, http_route, http_routes, http_serve_routes, http_get, http_post, tcp_listen, tcp_close, local_port

def hello(request: HttpRequest) -> HttpResponse:
    return HttpResponse(status=200, status_text="OK", headers=[], body="hello " + request.path)

def echo(request: HttpRequest) -> HttpResponse:
    return HttpResponse(status=201, status_text="Created", headers=[], body="echo:" + request.body)

def serve_routes(port: int, routes: HttpRoutes) -> unit:
    match http_serve_routes("127.0.0.1", port, routes):
        case Ok(_):
            unit
        case Err(_):
            unit

def free_port() -> int:
    match tcp_listen("127.0.0.1", 0):
        case Err(_error):
            return 0
        case Ok(listener):
            match local_port(listener):
                case Ok(port):
                    let _closed = tcp_close(listener)
                    return port
                case Err(_error):
                    return 0

def main() -> unit:
    let port = free_port()
    let routes = http_routes(
        [http_route("GET", "/hello"), http_route("POST", "/echo"), http_route("GET", "/api/*")],
        [hello, echo, hello])
    let server = spawn(fn() -> unit: serve_routes(port, routes))
    sleep_ms(200)
    match http_get("127.0.0.1", port, "/hello"):
        case Ok(response):
            print(response.status)
            print(response.body)
        case Err(_error):
            print("get failed")
    match http_post("127.0.0.1", port, "/echo", "data1"):
        case Ok(response):
            print(response.status)
            print(response.body)
        case Err(_error):
            print("post failed")
    match http_get("127.0.0.1", port, "/api/users"):
        case Ok(response):
            print(response.body)
        case Err(_error):
            print("api failed")
    match http_get("127.0.0.1", port, "/missing"):
        case Ok(response):
            print(response.status)
            print(response.body)
        case Err(_error):
            print("missing failed")
    print("routes done")
|pia}
  in
  run_program "http routes" routes_source
    "200\n\
     hello /hello\n\
     201\n\
     echo:data1\n\
     hello /api/users\n\
     404\n\
     not found\n\
     routes done\n";
  let select_source =
    {pia|#[expose(main)]
#[privileges(net.connect, net.listen, net.accept, net.send, net.recv, net.close, net.local_port, stdio.print, time.sleep)]

from std_io import print
from std_time import sleep_ms
from std_net import tcp_listen, tcp_close, tcp_connect, local_port, net_error_text

def delayed_send(ch: channel[int]) -> unit:
    sleep_ms(300)
    send(ch, 7)

def main() -> unit:
    match tcp_listen("127.0.0.1", 0):
        case Err(error):
            panic("listen failed: " + net_error_text(error))
        case Ok(listener):
            match local_port(listener):
                case Ok(port):
                    match tcp_connect("127.0.0.1", port):
                        case Err(error):
                            panic("connect failed: " + net_error_text(error))
                        case Ok(client):
                            let ch: channel[int] = channel()
                            let sender = spawn(fn() -> unit: delayed_send(ch))
                            select:
                                case ready = readable(listener):
                                    print("listener readable")
                                    print(ready == listener)
                                case v = recv(ch):
                                    print("channel")
                                    print(v)
                            block_on(sender)
                            let _closed_client = tcp_close(client)
                            let _closed_listener = tcp_close(listener)
                            print("select done")
                case Err(error):
                    panic("local_port failed: " + net_error_text(error))
|pia}
  in
  run_program "select readable" select_source
    "listener readable\ntrue\nselect done\n";
  (* TLS: verified client rejects a self-signed server cert. (There
     is no unauthenticated tls_connect anymore.) *)
  let cert_path = Filename.concat directory "cert.pem" in
  let key_path = Filename.concat directory "key.pem" in
  let openssl_status =
    Sys.command
      ("openssl req -x509 -newkey rsa:2048 -nodes -keyout "
     ^ Filename.quote key_path ^ " -out " ^ Filename.quote cert_path
     ^ " -days 1 -subj /CN=localhost -addext \
        subjectAltName=IP:127.0.0.1,DNS:localhost >/dev/null 2>&1")
  in
  if openssl_status <> 0 then
    check "tls verified rejects self-signed (openssl unavailable, skipped)" true
  else
    let tls_source =
      "#[expose(main)]\n"
      ^ "#[privileges(net.tls, net.connect, net.listen, net.accept, net.send, \
         net.recv, net.close, net.local_port, stdio.print, time.sleep)]\n\n"
      ^ "from std_io import print\n" ^ "from std_time import sleep_ms\n"
      ^ "from std_net import TlsListener, tls_listen, tls_accept, \
         tls_listener_close, tls_connect_verified, tls_send, \
         tls_recv, tls_close, tcp_listen, tcp_close, local_port, \
         net_error_text\n\n" ^ "def serve_one(listener: TlsListener) -> unit:\n"
      ^ "    match tls_accept(listener):\n" ^ "        case Err(_error):\n"
      ^ "            unit\n" ^ "        case Ok(client):\n"
      ^ "            match tls_recv(client, 1024):\n"
      ^ "                case Ok(_data):\n"
      ^ "                    let _sent = tls_send(client, \"pong\")\n"
      ^ "                    let _closed = tls_close(client)\n"
      ^ "                    unit\n" ^ "                case Err(_error):\n"
      ^ "                    let _closed = tls_close(client)\n"
      ^ "                    unit\n\n" ^ "def free_port() -> int:\n"
      ^ "    match tcp_listen(\"127.0.0.1\", 0):\n"
      ^ "        case Err(_error):\n" ^ "            return 0\n"
      ^ "        case Ok(listener):\n"
      ^ "            match local_port(listener):\n"
      ^ "                case Ok(port):\n"
      ^ "                    let _closed = tcp_close(listener)\n"
      ^ "                    return port\n"
      ^ "                case Err(_error):\n"
      ^ "                    return 0\n\n" ^ "def main() -> unit:\n"
      ^ "    let port = free_port()\n" ^ "    match tls_listen(port, \""
      ^ cert_path ^ "\", \"" ^ key_path ^ "\"):\n"
      ^ "        case Err(error):\n"
      ^ "            panic(\"tls_listen failed: \" + net_error_text(error))\n"
      ^ "        case Ok(listener):\n"
      ^ "            let first = spawn(fn() -> unit: serve_one(listener))\n"
      ^ "            sleep_ms(100)\n"
      ^ "            match tls_connect_verified(\"127.0.0.1\", port):\n"
      ^ "                case Ok(_sock):\n"
      ^ "                    print(\"verified-ok\")\n"
      ^ "                case Err(_error):\n"
      ^ "                    print(\"verified-rejected\")\n"
      ^ "            block_on(first)\n"
      ^ "            let _closed = tls_listener_close(listener)\n"
      ^ "            print(\"done\")\n"
    in
    run_program "tls verified" tls_source "verified-rejected\ndone\n";
    let https_source =
      "#[expose(main)]\n"
      ^ "#[privileges(net.tls, net.connect, net.listen, net.accept, net.send, \
         net.recv, net.close, net.local_port, stdio.print, time.sleep)]\n\n"
      ^ "from std_io import print\n" ^ "from std_time import sleep_ms\n"
      ^ "from std_net import https_get, https_serve, HttpRequest, \
         HttpResponse, tcp_listen, tcp_close, local_port\n\n"
      ^ "def handler(request: HttpRequest) -> HttpResponse:\n"
      ^ "    return HttpResponse(status=200, status_text=\"OK\", headers=[], \
         body=\"secret-ok\")\n\n"
      ^ "def serve_https(port: int, cert_path: str, key_path: str) -> unit:\n"
      ^ "    match https_serve(port, cert_path, key_path, handler):\n"
      ^ "        case Ok(_):\n" ^ "            unit\n"
      ^ "        case Err(_):\n" ^ "            unit\n\n"
      ^ "def free_port() -> int:\n"
      ^ "    match tcp_listen(\"127.0.0.1\", 0):\n"
      ^ "        case Err(_error):\n" ^ "            return 0\n"
      ^ "        case Ok(listener):\n"
      ^ "            match local_port(listener):\n"
      ^ "                case Ok(port):\n"
      ^ "                    let _closed = tcp_close(listener)\n"
      ^ "                    return port\n"
      ^ "                case Err(_error):\n"
      ^ "                    return 0\n\n" ^ "def main() -> unit:\n"
      ^ "    let port = free_port()\n"
      ^ "    let server = spawn(fn() -> unit: serve_https(port, \"" ^ cert_path
      ^ "\", \"" ^ key_path ^ "\"))\n" ^ "    sleep_ms(200)\n"
      ^ "    match https_get(\"127.0.0.1\", port, \"/x\"):\n"
      ^ "        case Err(_error):\n"
      ^ "            print(\"https-rejected\")\n"
      ^ "        case Ok(_response):\n"
      ^ "            print(\"https-accepted\")\n" ^ "    print(\"done\")\n"
    in
    run_program "https verified rejects self-signed" https_source
      "https-rejected\ndone\n"

let test_runtime_errors_catchable () =
  let directory = Filename.temp_file "pia-runtime-errors" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "errors.pia" in
  let source =
    {pia|#[expose(main)]

from std_io import print

def main() -> unit:
    let xs = [1, 2, 3]
    try:
        print(xs[9])
    case _:
        print("caught bounds")
    try:
        print(10 / 0)
    case _:
        print("caught div0")
    try:
        print(to_int("abc"))
    case _:
        print("caught to_int")
    try:
        print(1 << 99)
    case _:
        print("caught shift")
    print("done")
|pia}
  in
  match
    Pia.build_source ~source_name ~contents:source ~options:snippet_options ()
  with
  | Error diagnostics ->
      check "runtime errors catchable builds" false;
      prerr_endline (Diagnostic.render_all diagnostics)
  | Ok artifact ->
      let log_path = artifact ^ ".test.log" in
      let status =
        Sys.command
          ("timeout 60 " ^ Filename.quote artifact ^ " > "
         ^ Filename.quote log_path ^ " 2>&1")
      in
      let output =
        let channel = open_in_bin log_path in
        Fun.protect
          ~finally:(fun () -> close_in_noerr channel)
          (fun () -> really_input_string channel (in_channel_length channel))
      in
      check "runtime errors catchable run" (status = 0);
      check_string "runtime errors catchable output"
        "caught bounds\ncaught div0\ncaught to_int\ncaught shift\ndone\n" output

let test_extended_c_backend () =
  let directory = Filename.temp_file "pia-extended" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "extended.pia" in
  let source =
    {pia|from std_io import print


from std_string import trim, lower, replace, split, join

record User:
    name: str
    age: int

enum Shape:
    Named(value: int, label: str, extra: bool)
    Other

def inc(x: int) -> int:
    return x + 1

def apply(f: int -> int, value: int) -> int:
    return f(value)

def check_guard() -> bool:
    print("guard")
    return true

def main() -> unit:
    match 1:
        case 1 | 2:
            print("or")
        case _:
            print("no")
    match Named(value=3, label="x", extra=true):
        case Named(label="x", value=number, extra=_):
            print(number)
        case Named(extra=_, label=_, value=_):
            print(0)
        case Other:
            print(0)
    let mut user = User(name="pia", age=1)
    user.age = user.age + 1
    print(user.age)
    print(apply(inc, 4))
    print(trim(" pia ") + lower("ABC"))
    print(replace("a,b", ",", "-"))
    print(split("a,b,c", ","))
    print(join(["a", "b"], "-"))
    match Some(1):
        case Some(_) | Some(1) if check_guard():
            print("or-guard")
        case _:
            print("no")
|pia}
  in
  match
    Pia.build_source ~source_name ~contents:source ~options:snippet_options ()
  with
  | Error diagnostics ->
      check "extended C backend builds" false;
      prerr_endline (Diagnostic.render_all diagnostics)
  | Ok artifact ->
      let log_path = artifact ^ ".test.log" in
      let status =
        Sys.command
          (Filename.quote artifact ^ " > " ^ Filename.quote log_path ^ " 2>&1")
      in
      let output =
        let channel = open_in_bin log_path in
        Fun.protect
          ~finally:(fun () -> close_in_noerr channel)
          (fun () -> really_input_string channel (in_channel_length channel))
      in
      check "extended C backend builds" true;
      check "extended C backend runs" (status = 0);
      check_string "extended C backend output"
        (String.concat "\n"
           [
             "or";
             "3";
             "2";
             "5";
             "piaabc";
             "a-b";
             "[a, b, c]";
             "a-b";
             "guard";
             "or-guard";
             "";
           ])
        output;
      if output <> "" && status <> 0 then prerr_endline output

let test_test_snapshots () =
  let project_root =
    match Sys.getenv_opt "DUNE_SOURCEROOT" with
    | Some root -> root
    | None -> Sys.getcwd ()
  in
  let executable = Filename.concat project_root "_build/default/bin/main.exe" in
  let directory = Filename.temp_file "pia-test-snapshots" ".tmp" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "sample_test.pia" in
  let snapshot_name = Filename.concat directory "sample_test.snap" in
  let write_source output =
    let channel = open_out_bin source_name in
    Fun.protect
      ~finally:(fun () -> close_out_noerr channel)
      (fun () ->
        output_string channel
          ("from std_io import print\n\n\
            def main() -> unit:\n\
           \    print(\"x\")\n\
           \    print(" ^ string_of_int output ^ ")"))
  in
  let run mode =
    let log = Filename.temp_file "pia-snapshot-test" ".log" in
    let status =
      Sys.command
        (Filename.quote executable ^ " test " ^ Filename.quote source_name ^ " "
       ^ mode ^ " > " ^ Filename.quote log ^ " 2>&1")
    in
    if Sys.file_exists log then Sys.remove log;
    status
  in
  write_source 1;
  check "pia test snapshot creates"
    (run "--snapshot" = 0 && Sys.file_exists snapshot_name);
  check "pia test snapshot verifies" (run "--snapshot" = 0);
  write_source 2;
  check "pia test snapshot rejects mismatch" (run "--snapshot" <> 0);
  check "pia test snapshot updates"
    (run "--update-snapshots" = 0 && run "--snapshot" = 0);
  check "pia test snapshot cleans generated test artifacts"
    ((not (Sys.file_exists (Filename.concat directory "sample_test.exe")))
    && (not (Sys.file_exists (Filename.concat directory "sample_test.exe.c")))
    && (not
          (Sys.file_exists (Filename.concat directory "sample_test.build.log")))
    && not (Sys.file_exists (Filename.concat directory "sample_test.test.log"))
    );
  let slow_name = Filename.concat directory "slow_test.pia" in
  let slow_channel = open_out_bin slow_name in
  Fun.protect
    ~finally:(fun () -> close_out_noerr slow_channel)
    (fun () ->
      output_string slow_channel
        "from std_time import sleep_ms\n\n\
         def main() -> unit:\n\
        \    sleep_ms(3000)\n");
  let run_full args =
    let log = Filename.temp_file "pia-test-options" ".log" in
    let status =
      Sys.command
        (Filename.quote executable ^ " test " ^ Filename.quote directory ^ " "
       ^ args ^ " > " ^ Filename.quote log ^ " 2>&1")
    in
    let output =
      let channel = open_in_bin log in
      Fun.protect
        ~finally:(fun () -> close_in_noerr channel)
        (fun () -> really_input_string channel (in_channel_length channel))
    in
    (try Sys.remove log with Sys_error _ -> ());
    (status, output)
  in
  let timeout_status, timeout_output = run_full "--timeout 1 --filter slow" in
  check "pia test --timeout kills slow tests"
    (timeout_status <> 0
    && string_contains timeout_output "timed out"
    && string_contains timeout_output "tests=1 failures=1");
  let filter_status, filter_output = run_full "--filter sample --timeout 5" in
  check "pia test --filter selects matching tests"
    (filter_status = 0 && string_contains filter_output "tests=1 failures=0");
  let jobs_status, jobs_output = run_full "-j 2 --timeout 10" in
  check "pia test -j runs tests in parallel workers"
    (jobs_status = 0 && string_contains jobs_output "tests=2 failures=0")

let test_formatter () =
  let source =
    "from std_io import print\n\n\
     def main() -> unit:\r\n\
     \r\n\n\
     \tprint(\"x\")   \n\n\n"
  in
  let expected =
    "from std_io import print\n\ndef main() -> unit:\n\n    print(\"x\")\n"
  in
  check_string
    "formatter normalizes blank space trailing space tabs final newline"
    expected
    (Pia.Pia_format.format_source source);
  let once = Pia.Pia_format.format_source source in
  check_string "formatter idempotent" once (Pia.Pia_format.format_source once);
  check_string "formatter empty source" ""
    (Pia.Pia_format.format_source " \n\n");
  let messy =
    "def main() -> unit:\n\
    \  if true:\n\
    \        print(\"x\")\n\
    \  else:\n\
    \            print(\"y\")\n"
  in
  let canonical =
    "def main() -> unit:\n\
    \    if true:\n\
    \        print(\"x\")\n\
    \    else:\n\
    \        print(\"y\")\n"
  in
  check_string "formatter reindents blocks canonically" canonical
    (Pia.Pia_format.format_source messy);
  check_string "formatter reindent idempotent" canonical
    (Pia.Pia_format.format_source canonical);
  check_string "formatter preserves comments at canonical depth"
    "def main() -> unit:\n    -- note\n    print(\"x\")\n"
    (Pia.Pia_format.format_source
       "def main() -> unit:\n        -- note\n  print(\"x\")\n");
  check_string "formatter bracket continuation and closing"
    "def main() -> unit:\n    let xs = [\n        1,\n        2,\n    ]\n"
    (Pia.Pia_format.format_source
       "def main() -> unit:\n  let xs = [\n1,\n        2,\n  ]\n");
  check_string "formatter falls back when lexer rejects indentation"
    "def main() -> unit:\n    print(1)\n  print(2)\n"
    (Pia.Pia_format.format_source
       "def main() -> unit:\n    print(1)\n  print(2)\n");
  (* Round-trip over every shipped source: formatting must be
     idempotent and the formatted text must still parse. The
     formatter is reindent-only, so a parse failure here means the
     reindenter mangled a block (match/try/closures/if bodies were
     silently truncated by the former AST-printer path). *)
  let root_directory =
    match Sys.getenv_opt "DUNE_SOURCEROOT" with
    | Some root -> root
    | None -> Sys.getcwd ()
  in
  let read_text path =
    let channel = open_in_bin path in
    Fun.protect
      ~finally:(fun () -> close_in_noerr channel)
      (fun () -> really_input_string channel (in_channel_length channel))
  in
  let round_trip directory_name =
    let directory = Filename.concat root_directory directory_name in
    if Sys.file_exists directory then
      Sys.readdir directory |> Array.to_list
      |> List.filter (fun name -> Filename.check_suffix name ".pia")
      |> List.sort String.compare
      |> List.iter (fun name ->
             let path = Filename.concat directory name in
             let label =
               "formatter round-trip: " ^ directory_name ^ "/" ^ name
             in
             if Sys.file_exists path && not (Sys.is_directory path) then
               let contents = read_text path in
               let formatted = Pia.Pia_format.format_source contents in
               let reparses =
                 try
                   ignore (Pia__Parser.parse_source ~file:path formatted);
                   true
                 with _ -> false
               in
               check label
                 (reparses
                 && String.equal formatted
                      (Pia.Pia_format.format_source formatted)))
  in
  round_trip "examples";
  round_trip "stdlib";
  round_trip "stdlib/tests"

let test_cli_tools () =
  let project_root =
    match Sys.getenv_opt "DUNE_SOURCEROOT" with
    | Some root -> root
    | None -> Sys.getcwd ()
  in
  let executable = Filename.concat project_root "_build/default/bin/main.exe" in
  let read_file path =
    try
      let channel = open_in_bin path in
      let contents =
        Fun.protect
          ~finally:(fun () -> close_in_noerr channel)
          (fun () -> really_input_string channel (in_channel_length channel))
      in
      Ok contents
    with Sys_error message -> Error message
  in
  let remove_if_exists path =
    if Sys.file_exists path then try Sys.remove path with Sys_error _ -> ()
  in
  let command args output =
    let log = Filename.temp_file "pia-cli-tool" ".log" in
    let status =
      Sys.command
        (Filename.quote executable ^ " " ^ args ^ " > " ^ Filename.quote log
       ^ " 2>&1")
    in
    let contents =
      match read_file log with Ok contents -> contents | Error _ -> ""
    in
    remove_if_exists log;
    let _ = output in
    (status, contents)
  in
  let directory = Filename.temp_file "pia-cli-tools" ".tmp" in
  Sys.remove directory;
  let source_name = Filename.concat directory "messy.pia" in
  let run_source = Filename.concat directory "run.pia" in
  let _ = directory in
  Sys.mkdir directory 0o700;
  let write path contents =
    let channel = open_out_bin path in
    Fun.protect
      ~finally:(fun () -> close_out_noerr channel)
      (fun () -> output_string channel contents)
  in
  write source_name
    "from std_io import print\n\n\
     def main() -> unit:   \n\n\n\
    \    print(\"x\")\n\n\n";
  let fmt_status, _ =
    command ("fmt --write " ^ Filename.quote source_name) ""
  in
  check "pia fmt --write status" (fmt_status = 0);
  let formatted =
    match read_file source_name with Ok contents -> contents | Error _ -> ""
  in
  check "pia fmt rewrites source"
    ((not (String.ends_with ~suffix:"\n\n\n" formatted))
    && not (String.ends_with ~suffix:"   \n" formatted));
  let check_status, _ =
    command ("fmt --check " ^ Filename.quote source_name) ""
  in
  check "pia fmt --check accepts formatted" (check_status = 0);
  write run_source
    "from std_io import print\n\ndef main() -> unit:\n    print(\"x\")\n";
  let doc_status, doc_output =
    command ("doc " ^ Filename.quote run_source) ""
  in
  check "pia doc status" (doc_status = 0);
  check "pia doc checked contract markdown"
    (string_contains doc_output "# run"
    && string_contains doc_output "```json"
    && string_contains doc_output "\"schema_version\":\"0.1\"");
  write run_source
    "#[expose(inc, main)]\n\n\
     -- Adds one to the input.\n\
     def inc(value: int) -> int:\n\
    \    return value + 1\n\n\
     def main() -> unit:\n\
    \    unit\n";
  let doc_comment_status, doc_comment_output =
    command ("doc " ^ Filename.quote run_source) ""
  in
  check "pia doc renders item sections from comments"
    (doc_comment_status = 0
    && string_contains doc_comment_output "## inc"
    && string_contains doc_comment_output "Adds one to the input.");
  let explain_status, explain_output = command "explain E_TYPE_MISMATCH" "" in
  check "pia explain"
    (explain_status = 0 && string_contains explain_output "E_TYPE_MISMATCH");
  let project = Filename.temp_file "pia-new-project" ".tmp" in
  Sys.remove project;
  let new_status, _ = command ("new " ^ Filename.quote project) "" in
  let generated_main = Filename.concat project "main.pia" in
  check "pia new scaffolds project"
    (new_status = 0
    && Sys.file_exists generated_main
    && Sys.file_exists (Filename.concat project "pia.toml")
    && Sys.file_exists (Filename.concat project "pia.lock"));
  let new_run_status, new_run_output =
    command ("run " ^ Filename.quote generated_main) ""
  in
  check "pia new generated program runs"
    (new_run_status = 0 && string_contains new_run_output "hello, pia");
  List.iter
    (fun name ->
      let path = Filename.concat project name in
      if Sys.file_exists path then Sys.remove path else write path "artifact")
    [
      "main.exe";
      "main.exe.c";
      "main.build.log";
      "main.test.log";
      "main.piai";
      "main.test";
    ];
  let clean_status, _ = command ("clean " ^ Filename.quote project) "" in
  check "pia clean removes generated artifacts preserves source"
    (clean_status = 0
    && Sys.file_exists generated_main
    && (not (Sys.file_exists (Filename.concat project "main.exe")))
    && (not (Sys.file_exists (Filename.concat project "main.exe.c")))
    && (not (Sys.file_exists (Filename.concat project "main.build.log")))
    && (not (Sys.file_exists (Filename.concat project "main.test.log")))
    && (not (Sys.file_exists (Filename.concat project "main.piai")))
    && not (Sys.file_exists (Filename.concat project "main.test")));
  let watch_status, watch_output =
    command ("watch " ^ Filename.quote run_source ^ " check --once") ""
  in
  check "pia watch runs check once"
    (watch_status = 0 && string_contains watch_output "ok");
  (* The non-once watcher follows the import graph: touching a
     dependency (not the entry file) must re-run the action. *)
  let watch_dep = Filename.concat directory "dep.pia" in
  let watch_main = Filename.concat directory "watchmain.pia" in
  write watch_dep "#[expose(answer)]\n\ndef answer() -> int:\n    return 1\n";
  write watch_main "from dep import answer\n\ndef main() -> unit:\n    unit\n";
  let watch_log = Filename.temp_file "pia-watch-loop" ".log" in
  let count_ok_lines () =
    match read_file watch_log with
    | Error _ -> 0
    | Ok contents ->
        let rec count index total =
          if index + 2 > String.length contents then total
          else if String.sub contents index 3 = "ok\n" then
            count (index + 3) (total + 1)
          else count (index + 1) total
        in
        count 0 0
  in
  let watch_pid =
    match Unix.fork () with
    | 0 ->
        let descriptor =
          Unix.openfile watch_log
            [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ]
            0o666
        in
        Unix.dup2 descriptor Unix.stdout;
        Unix.dup2 descriptor Unix.stderr;
        Unix.execv executable [| executable; "watch"; watch_main; "check" |]
    | pid -> pid
  in
  Unix.sleepf 2.0;
  write watch_dep "#[expose(answer)]\n\ndef answer() -> int:\n    return 2\n";
  let watch_detected =
    let rec poll attempts =
      if count_ok_lines () >= 2 then true
      else if attempts <= 0 then false
      else (
        Unix.sleepf 0.5;
        poll (attempts - 1))
    in
    poll 16
  in
  (try Unix.kill watch_pid Sys.sigterm with Unix.Unix_error _ -> ());
  ignore (Unix.waitpid [] watch_pid);
  check "pia watch follows import graph dependencies" watch_detected;
  (* Dynamic grants: host-configured via PIA_GRANTS, default deny. *)
  let grant_source =
    "#[expose(main)]\n\
     #[privileges(stdio.print)]\n\n\
     from std_io import print\n\
     from std_security import has_grant\n\n\
     def main() -> unit:\n\
    \    print(has_grant(\"net.connect\", \"example.com\"))\n\
    \    print(has_grant(\"net.connect\", \"evil.com\"))\n\
    \    print(has_grant(\"fs.read\", \"/tmp/data/file.txt\"))\n\
    \    print(has_grant(\"process.exec\", \"anything\"))\n"
  in
  let grant_source_name = Filename.concat directory "grants.pia" in
  write grant_source_name grant_source;
  let previous_grants = Sys.getenv_opt "PIA_GRANTS" in
  Unix.putenv "PIA_GRANTS" "net.connect:example.com,fs.read:/tmp/*";
  let grant_status, grant_output =
    command ("run " ^ Filename.quote grant_source_name) ""
  in
  Unix.putenv "PIA_GRANTS" "";
  let grant_deny_status, grant_deny_output =
    command ("run " ^ Filename.quote grant_source_name) ""
  in
  (match previous_grants with
  | Some value -> Unix.putenv "PIA_GRANTS" value
  | None -> Unix.putenv "PIA_GRANTS" "");
  check "dynamic grants honor PIA_GRANTS entries"
    (grant_status = 0
    && string_contains grant_output "true\nfalse\ntrue\nfalse\n");
  check "dynamic grants default-deny without configuration"
    (grant_deny_status = 0
    && string_contains grant_deny_output "false\nfalse\nfalse\nfalse\n");
  (* Runtime enforcement: with PIA_GRANTS configured, gated
     primitives deny operations outside the granted scope and
     allow the ones inside it. *)
  let grant_write_source =
    "#[expose(main)]\n\
     #[privileges(filesystem.write, stdio.print)]\n\n\
     from std_fs import write_file, fs_error_text\n\
     from std_io import print\n\n\
     def main() -> unit:\n\
    \    match write_file(\"/tmp/pia-grant-denied.txt\", \"x\"):\n\
    \        case Ok(_):\n\
    \            print(\"wrote\")\n\
    \        case Err(e):\n\
    \            print(\"err:\" + fs_error_text(e))\n"
  in
  let grant_write_name = Filename.concat directory "grant_write.pia" in
  write grant_write_name grant_write_source;
  Unix.putenv "PIA_GRANTS" "filesystem.write:/tmp/pia-grant-ok-*";
  let grant_write_denied_status, grant_write_denied_output =
    command ("run " ^ Filename.quote grant_write_name) ""
  in
  check "dynamic grants enforce filesystem.write scope at runtime"
    (grant_write_denied_status <> 0
    && string_contains grant_write_denied_output "privilege denied");
  let grant_write_ok_source =
    "#[expose(main)]\n\
     #[privileges(filesystem.write, stdio.print)]\n\n\
     from std_fs import write_file, fs_error_text\n\
     from std_io import print\n\n\
     def main() -> unit:\n\
    \    match write_file(\"/tmp/pia-grant-ok-1.txt\", \"x\"):\n\
    \        case Ok(_):\n\
    \            print(\"wrote\")\n\
    \        case Err(e):\n\
    \            print(\"err:\" + fs_error_text(e))\n"
  in
  let grant_write_ok_name = Filename.concat directory "grant_write_ok.pia" in
  write grant_write_ok_name grant_write_ok_source;
  let grant_write_ok_status, grant_write_ok_output =
    command ("run " ^ Filename.quote grant_write_ok_name) ""
  in
  Unix.putenv "PIA_GRANTS" "";
  check "dynamic grants allow granted filesystem.write scope"
    (grant_write_ok_status = 0 && string_contains grant_write_ok_output "wrote");
  remove_if_exists "/tmp/pia-grant-ok-1.txt";
  remove_if_exists "/tmp/pia-grant-denied.txt";
  let repl_input = Filename.temp_file "pia-repl-input" ".txt" in
  let repl_output = Filename.temp_file "pia-repl-output" ".txt" in
  write repl_input
    "1 + 1\n\
     \"x\"\n\
     let mut counter = 40\n\
     counter + 2\n\
     counter = 42\n\
     counter\n\
     def double(value: int) -> int:\n\
    \    return value * 2\n\n\
     double(21)\n\
     let xs = [1,\n\
     2,\n\
     3]\n\
     xs\n\
     let total = (10 +\n\
     5)\n\
     total\n\
     let greeting = \"ab\" +\n\
     \"cd\"\n\
     greeting\n\
     if 1 < 2:\n\
    \    print(\"branch-yes\")\n\n\
     match 1:\n\
    \    case 1:\n\
    \        print(\"matched-one\")\n\
    \    case _:\n\
    \        print(\"other\")\n\n\
     double(\n\
     21)\n\
     let trailing = [\n\
     1,\n\
     2,\n\
     ]\n\
     trailing\n\
     :type counter\n\
     :type [1, 2]\n\
     :help\n";
  let repl_status =
    Sys.command
      (Filename.quote executable ^ " repl < " ^ Filename.quote repl_input
     ^ " > " ^ Filename.quote repl_output ^ " 2>&1")
  in
  let repl_contents =
    match read_file repl_output with Ok contents -> contents | Error _ -> ""
  in
  remove_if_exists repl_input;
  remove_if_exists repl_output;
  check "pia repl evaluates checked expressions"
    (repl_status = 0
    && string_contains repl_contents "2"
    && string_contains repl_contents "x");
  check "pia repl bindings and definitions persist across lines"
    (string_contains repl_contents "42");
  check "pia repl multiline brackets and trailing operators"
    (string_contains repl_contents "[1, 2, 3]"
    && string_contains repl_contents "15"
    && string_contains repl_contents "abcd");
  check "pia repl multiline trailing comma list"
    (string_contains repl_contents "[1, 2]");
  check "pia repl multiline statement blocks"
    (string_contains repl_contents "branch-yes"
    && string_contains repl_contents "matched-one");
  check "pia repl :type prints expression types"
    (string_contains repl_contents "pia> int"
    && string_contains repl_contents "pia> list[int]");
  check "pia repl :help prints command help"
    (string_contains repl_contents ":type <expr>")

let test_generic_stdlib () =
  check_ok "shipped generic std_option std_result std_list APIs"
    {pia|from std_io import print


from std_list import map, filter, reverse, append, flatten, take, drop, zip, contains, find
from std_option import unwrap_or, map as option_map
from std_result import map as result_map, map_err, unwrap_or as result_unwrap

def inc(value: int) -> int:
    return value + 1

def inc_str(value: int) -> str:
    return to_str(value + 1)

def main() -> unit:
    let numbers = [1, 2, 3]
    print(map(inc, numbers))
    print(map(inc_str, numbers))
    print(filter(fn(value: int): value > 1, numbers))
    print(reverse(numbers))
    print(append(numbers, [4]))
    print(flatten([[1], [2, 3]]))
    print(take(numbers, 2))
    print(drop(numbers, 1))
    print(zip(numbers, ["a", "b"]))
    print(contains(numbers, 2))
    print(unwrap_or(find(fn(value: int): value > 1, numbers), 0))
    print(unwrap_or(option_map(inc, Some(1)), 0))
    print(result_unwrap(result_map(inc, Ok(1)), 0))
    print(result_unwrap(map_err(fn(value: str): value + "!", Err("x")), Ok(0)))
|pia}

let test_stdlib_libraries () =
  let directory = Filename.temp_file "pia-stdlib" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "main.pia" in
  let source =
    {pia|from std_io import print


from std_list import map, filter, range, sum, find, zip, max_value
from std_string import pad_left, truncate, words, repeat, center
from std_math import clamp, gcd, pow, factorial
from std_option import unwrap_or
from std_result import map as result_map, unwrap_or as result_unwrap

def inc(x: int) -> int:
    return x + 1

def positive(x: int) -> bool:
    return x > 0

def main() -> unit:
    let values = map(inc, range(0, 5))
    print(values)
    print(sum(values))
    print(unwrap_or(find(positive, values), -1))
    print(unwrap_or(max_value(values), -1))
    print(pad_left("7", 3, "0"))
    print(center("x", 5, "-"))
    print(truncate("hello world", 8))
    print(words("hello pia world"))
    print(repeat("ab", 3))
    print(clamp(99, 0, 10))
    print(gcd(84, 30))
    print(pow(2, 8))
    print(factorial(5))
    print(result_unwrap(result_map(inc, Ok(1)), 0))
|pia}
  in
  match
    Pia.build_source ~source_name ~contents:source ~options:snippet_options ()
  with
  | Error diagnostics ->
      check "stdlib libraries build" false;
      prerr_endline (Diagnostic.render_all diagnostics)
  | Ok artifact ->
      let log_path = artifact ^ ".test.log" in
      let status =
        Sys.command
          (Filename.quote artifact ^ " > " ^ Filename.quote log_path ^ " 2>&1")
      in
      let output =
        let channel = open_in_bin log_path in
        Fun.protect
          ~finally:(fun () -> close_in_noerr channel)
          (fun () -> really_input_string channel (in_channel_length channel))
      in
      check "stdlib libraries build" (Sys.file_exists artifact);
      check "stdlib libraries run" (status = 0);
      check_string "stdlib libraries output"
        (String.concat "\n"
           [
             "[1, 2, 3, 4, 5]";
             "15";
             "1";
             "5";
             "007";
             "--x--";
             "hello...";
             "[hello, pia, world]";
             "ababab";
             "10";
             "6";
             "256";
             "120";
             "2";
             "";
           ])
        output;
      if status <> 0 then prerr_endline output

let test_local_module_precedence () =
  let directory = Filename.temp_file "pia-stdlib-local" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let write_file path contents =
    let channel = open_out_bin path in
    Fun.protect
      ~finally:(fun () -> close_out_noerr channel)
      (fun () -> output_string channel contents)
  in
  write_file
    (Filename.concat directory "std_list.pia")
    "#[expose(sum)]\n\ndef sum(items: list[int]) -> int:\n    return 99\n";
  let source_name = Filename.concat directory "main.pia" in
  let log_path = directory ^ "/local.log" in
  let source =
    "from std_io import print\n\n\
     from std_list import sum\n\n\
     def main() -> unit:\n\
    \    print(sum([1]))"
  in
  match
    Pia.build_source ~source_name ~contents:source ~options:snippet_options ()
  with
  | Error diagnostics ->
      check "local modules shadow shipped stdlib" false;
      prerr_endline (Diagnostic.render_all diagnostics)
  | Ok artifact ->
      let status =
        Sys.command
          (Filename.quote artifact ^ " > " ^ Filename.quote log_path ^ " 2>&1")
      in
      let output =
        let channel = open_in_bin log_path in
        Fun.protect
          ~finally:(fun () -> close_in_noerr channel)
          (fun () -> really_input_string channel (in_channel_length channel))
      in
      check "local modules shadow shipped stdlib" (status = 0 && output = "99\n")

let test_strict_c_warnings () =
  let directory = Filename.temp_file "pia-strict" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "strict.pia" in
  let source =
    {pia|
#[expose(main)]

from std_io import print

record Token:
    raw: int

def read_raw['a](token: Token) -> int:
    let r = &'a token
    let v = r.raw
    return token.raw + v

def bump['a](token: Token) -> int:
    let m = &'a mut token
    m.raw = m.raw + 1
    return token.raw

def main() -> unit:
    print("strict")
    print(read_raw(Token(raw=5)))
    print(bump(Token(raw=7)))
|pia}
  in
  let root_directory =
    match Sys.getenv_opt "DUNE_SOURCROOT" with
    | Some root -> root
    | None -> Sys.getcwd ()
  in
  let runtime_dir =
    let from_env = Sys.getenv_opt "PIA_RUNTIME_DIR" in
    let cwd = Sys.getcwd () in
    let exe_dir = Filename.dirname Sys.executable_name in
    let canonical_exe_dir =
      if Filename.is_relative exe_dir then Filename.concat cwd exe_dir
      else exe_dir
    in
    let repo_root =
      Filename.dirname (Filename.dirname (Filename.dirname canonical_exe_dir))
    in
    let candidates =
      (match from_env with Some dir when dir <> "" -> [ dir ] | _ -> [])
      @ [
          Filename.concat root_directory "runtime";
          "runtime";
          Filename.concat cwd "../runtime";
          Filename.concat canonical_exe_dir "../runtime";
          Filename.concat repo_root "runtime";
        ]
    in
    match
      List.find_opt
        (fun dir ->
          Sys.file_exists (Filename.concat dir "pia_runtime.c")
          && Sys.file_exists (Filename.concat dir "pia_runtime.h"))
        candidates
    with
    | Some dir -> dir
    | None -> Filename.concat root_directory "runtime"
  in
  let cc =
    match Sys.getenv_opt "CC" with Some c when c <> "" -> c | _ -> "cc"
  in
  let strict_compile name args =
    let log_path = Filename.concat directory (name ^ ".log") in
    let command =
      String.concat " "
        ([ Filename.quote cc; "-std=c99"; "-Wall"; "-Wextra"; "-Werror" ]
        @ args
        @ [ "2>" ^ Filename.quote log_path ])
    in
    let status = Sys.command command in
    check name (status = 0);
    if status <> 0 then
      let channel = open_in_bin log_path in
      let contents =
        Fun.protect
          ~finally:(fun () -> close_in_noerr channel)
          (fun () -> really_input_string channel (in_channel_length channel))
      in
      prerr_endline contents
  in
  match
    Pia.build_source ~source_name ~contents:source ~options:snippet_options ()
  with
  | Error diagnostics ->
      check "strict generated C compiles" false;
      prerr_endline (Diagnostic.render_all diagnostics)
  | Ok artifact ->
      strict_compile "strict generated C compiles"
        [
          "-I" ^ Filename.quote runtime_dir;
          "-fsyntax-only";
          Filename.quote (artifact ^ ".c");
        ];
      (* Every pia_runtime*.c in the runtime directory, by the same
         convention the compiler and scripts use. *)
      let runtime_sources =
        (try Array.to_list (Sys.readdir runtime_dir) with Sys_error _ -> [])
        |> List.filter (fun name ->
               String.starts_with ~prefix:"pia_runtime" name
               && Filename.check_suffix name ".c")
        |> List.sort String.compare
      in
      List.iter
        (fun name ->
          let obj = Filename.chop_suffix name ".c" ^ ".o" in
          strict_compile
            ("strict runtime C compiles: " ^ name)
            [
              "-I" ^ Filename.quote runtime_dir;
              "-c";
              Filename.quote (Filename.concat runtime_dir name);
              "-o";
              Filename.quote (Filename.concat directory obj);
            ])
        runtime_sources

let test_bare_none () =
  check_ok "bare None construction"
    "def main() -> unit:\n\
    \    let value = None\n\
    \    match value:\n\
    \        case None:\n\
    \            unit\n\
    \        case Some(_):\n\
    \            unit"

let test_gated_primitives () =
  expect_error "internal __read_file primitive outside std_fs" "E_TYPE_UNKNOWN"
    "def main() -> unit:\n    __read_file(\"x\")";
  expect_error "internal __get_env primitive outside std_env" "E_TYPE_UNKNOWN"
    "def main() -> unit:\n    __get_env(\"X\")";
  expect_error "internal __now primitive outside std_time" "E_TYPE_UNKNOWN"
    "def main() -> unit:\n    __now()";
  expect_error "internal __random_int primitive outside std_rng"
    "E_TYPE_UNKNOWN" "def main() -> unit:\n    __random_int(1, 6)";
  expect_error "internal __tcp_connect primitive outside std_net"
    "E_TYPE_UNKNOWN" "def main() -> unit:\n    __tcp_connect(\"127.0.0.1\", 80)";
  expect_error "tcp_connect under pure effect" "E_PURE_VIOLATION"
    "#[effect(pure)]\n\n\
     from std_net import tcp_connect\n\n\
     def main() -> unit:\n\
    \    match tcp_connect(\"127.0.0.1\", 80):\n\
    \        case Ok(_):\n\
    \            unit\n\
    \        case Err(_):\n\
    \            unit";
  expect_error "tcp_connect wrong argument type" "E_TYPE_MISMATCH"
    "from std_net import tcp_connect\n\n\
     def main() -> unit:\n\
    \    match tcp_connect(\"127.0.0.1\", \"80\"):\n\
    \        case Ok(_):\n\
    \            unit\n\
    \        case Err(_):\n\
    \            unit";
  expect_error "internal __sha256 primitive outside std_crypto" "E_TYPE_UNKNOWN"
    "def main() -> unit:\n    __sha256(\"x\")";
  expect_error "internal __random_bytes primitive outside std_crypto"
    "E_TYPE_UNKNOWN" "def main() -> unit:\n    __random_bytes(32)";
  (* Provenance: a local file named std_crypto.pia outside a stdlib
     root must not reach the primitives by name alone. *)
  (match
     Pia.check_source ~source_name:"/tmp/pia-shadow-check/std_crypto.pia"
       ~contents:
         "#[expose(main)]\n\n\
          def main() -> unit:\n\
         \    let _ = __sha256(\"x\")\n\
         \    unit\n"
       ~options:snippet_options ()
   with
  | Ok () -> check "shadow std_crypto module cannot call __sha256" false
  | Error diagnostics ->
      check "shadow std_crypto module cannot call __sha256"
        (List.exists
           (fun diagnostic -> diagnostic.Diagnostic.code = "E_TYPE_UNKNOWN")
           diagnostics));
  expect_error "sha256_hex under pure effect" "E_PURE_VIOLATION"
    "#[effect(pure)]\n\n\
     from std_crypto import sha256_hex\n\n\
     def main() -> unit:\n\
    \    let _digest = sha256_hex(\"x\")";
  check_ok "sha256_hex under declared crypto effect"
    "#[effect(crypto)]\n\n\
     from std_crypto import sha256_hex\n\n\
     def main() -> unit:\n\
    \    let _digest = sha256_hex(\"x\")";
  expect_error "encrypt wrong argument type" "E_TYPE_MISMATCH"
    "from std_crypto import encrypt\n\n\
     def main() -> unit:\n\
    \    match encrypt(\"k\", 1):\n\
    \        case Ok(_):\n\
    \            unit\n\
    \        case Err(_):\n\
    \            unit";
  expect_error "read_file under pure effect" "E_PURE_VIOLATION"
    "#[effect(pure)]\n\n\
     from std_fs import read_file, fs_error_text\n\n\
     def main() -> unit:\n\
    \    match read_file(\"x\"):\n\
    \        case Ok(_):\n\
    \            unit\n\
    \        case Err(_):\n\
    \            unit";
  expect_error "read_file wrong argument type" "E_TYPE_MISMATCH"
    "from std_fs import read_file, fs_error_text\n\n\
     def main() -> unit:\n\
    \    match read_file(1):\n\
    \        case Ok(_):\n\
    \            unit\n\
    \        case Err(_):\n\
    \            unit";
  expect_error "internal __secret_wrap primitive outside std_security"
    "E_TYPE_UNKNOWN" "def main() -> unit:\n    __secret_wrap(1)";
  expect_error "internal __html_escape primitive outside std_html"
    "E_TYPE_UNKNOWN" "def main() -> unit:\n    __html_escape(\"x\")";
  expect_error "internal __has_grant primitive outside std_security"
    "E_TYPE_UNKNOWN"
    "def main() -> unit:\n    __has_grant(\"net.connect\", \"example.com\")";
  expect_error "internal __tenant_id primitive outside std_security"
    "E_TYPE_UNKNOWN" "def main() -> unit:\n    __tenant_id(\"acme\")";
  expect_error "tenant pairing rejects mismatched literal tenant"
    "E_TYPE_MISMATCH"
    "from std_security import tenant_id, tenant_scoped_for, open_for_tenant\n\n\
     def f() -> str:\n\
    \    let acme = tenant_id(\"acme\")\n\
    \    let globex = tenant_id(\"globex\")\n\
    \    let note = tenant_scoped_for(acme, \"x\")\n\
    \    return open_for_tenant(note, globex)";
  expect_error "tenant pairing rejects dynamic tenant for scoped value"
    "E_TYPE_MISMATCH"
    "from std_security import tenant_id, tenant_scoped_for, open_for_tenant\n\n\
     def f(name: str) -> str:\n\
    \    let acme = tenant_id(\"acme\")\n\
    \    let dynamic = tenant_id(name)\n\
    \    let note = tenant_scoped_for(acme, \"x\")\n\
    \    return open_for_tenant(note, dynamic)";
  check_ok "tenant pairing accepts matching literal tenant"
    "from std_security import tenant_id, tenant_scoped_for, open_for_tenant\n\n\
     def f() -> str:\n\
    \    let acme = tenant_id(\"acme\")\n\
    \    let note = tenant_scoped_for(acme, \"x\")\n\
    \    return open_for_tenant(note, acme)";
  expect_error "tenant singleton encoding is injective (a/b vs a_b)"
    "E_TYPE_MISMATCH"
    "from std_security import tenant_id, tenant_scoped_for, open_for_tenant\n\n\
     def f() -> str:\n\
    \    let scoped_tenant = tenant_id(\"a/b\")\n\
    \    let other_tenant = tenant_id(\"a_b\")\n\
    \    let note = tenant_scoped_for(scoped_tenant, \"x\")\n\
    \    return open_for_tenant(note, other_tenant)";
  expect_error "extern symbol must be a plain C identifier" "E_FFI"
    "#[privileges(ffi.native)]\n\n\
     #[extern(foo.bar)]\n\
     extern def c_foo(values: list[int]) -> int\n\n\
     def main() -> unit:\n\
    \    unit";
  expect_error "trust hash pin must match module source" "E_TRUST_HASH_MISMATCH"
    "#[trust(hash \"sha256:0000000000000000000000000000000000000000000000000000000000000000\")]\n\n\
     def main() -> unit:\n\
    \    unit";
  expect_error "unauthenticated tls_connect removed from std_net"
    "E_IMPORT_UNKNOWN_NAME"
    "from std_net import tls_connect\n\n\
     def main() -> unit:\n\
    \    unit";
  expect_error "spawn capturing let mut variable rejected"
    "E_SPAWN_SHARED_MUT"
    "def main() -> unit:\n\
    \    let mut n = 0\n\
    \    let task = spawn(fn() -> unit: n = n + 1)\n\
    \    block_on(task)";
  expect_error "spawn capturing mutable reference rejected"
    "E_SPAWN_SHARED_MUT"
    "record Cell:\n\
    \    value: int\n\n\
     def main() -> unit:\n\
    \    let mut cell = Cell(value = 0)\n\
    \    let r = &mut cell\n\
    \    let task = spawn(fn() -> unit: r.value = 42)\n\
    \    block_on(task)";
  check_ok "spawn with unrelated mutable local in scope"
    "def main() -> unit:\n\
    \    let mut index = 0\n\
    \    let mut total = 0\n\
    \    while index < 3:\n\
    \        let future = spawn_value(fn() -> int: 1)\n\
    \        total = total + await(future)\n\
    \        index = index + 1";
  check_ok "spawn capturing let mut under allow_spawn_shared_mut policy"
    "#[policy(allow_spawn_shared_mut)]\n\n\
     def main() -> unit:\n\
    \    let mut n = 0\n\
    \    let task = spawn(fn() -> unit: n = n + 1)\n\
    \    block_on(task)";
  check_ok "tenant id minted and compared via std_security"
    "from std_security import tenant_id, tenant_same\n\n\
     def f() -> bool:\n\
    \    return tenant_same(tenant_id(\"a\"), tenant_id(\"a\"))";
  expect_error "internal __exec_argv primitive outside std_process"
    "E_TYPE_UNKNOWN" "def main() -> unit:\n    __exec_argv(\"x\")";
  expect_error "internal __try_parse_int primitive outside std_string"
    "E_TYPE_UNKNOWN" "def main() -> unit:\n    __try_parse_int(\"1\")";
  expect_error "internal __try_parse_float primitive outside std_string"
    "E_TYPE_UNKNOWN" "def main() -> unit:\n    __try_parse_float(\"1.5\")";
  expect_error "print of Secret and TenantScoped combined reject"
    "E_SECRET_PUBLIC"
    "from std_io import print\n\
     from std_security import secret, tenant_scoped\n\n\
     def main() -> unit:\n\
    \    print(secret(\"ab\") + tenant_scoped(\"cd\"))";
  expect_error "print of Secret value" "E_SECRET_PUBLIC"
    "from std_io import print\n\
     from std_security import secret\n\n\
     def main() -> unit:\n\
    \    print(secret(\"x\"))";
  expect_error "eprint of attribute-secret value" "E_SECRET_PUBLIC"
    "from std_io import eprint\n\n\
     #[data(secret)]\n\
     API_KEY = \"x\"\n\n\
     def main() -> unit:\n\
    \    eprint(API_KEY)";
  expect_error "panic message with attribute-secret value" "E_SECRET_PUBLIC"
    "#[data(secret)]\n\
     API_KEY = \"x\"\n\n\
     def main() -> unit:\n\
    \    panic(API_KEY)";
  check_ok "assert condition may be secret-derived"
    "#[data(secret)]\n\
     KEY_INT = 1\n\n\
     def main() -> unit:\n\
    \    assert(KEY_INT == 1, \"equal\")";
  expect_error "write_file of attribute-secret value" "E_SECRET_PUBLIC"
    "from std_fs import write_file\n\n\
     #[data(secret)]\n\
     API_KEY = \"x\"\n\n\
     def main() -> unit:\n\
    \    match write_file(\"out.txt\", API_KEY):\n\
    \        case Ok(_):\n\
    \            unit\n\
    \        case Err(_):\n\
    \            unit";
  check_ok "write_file of declassified secret value"
    "from std_fs import write_file\n\n\
     #[data(secret)]\n\
     API_KEY = \"x\"\n\n\
     def main() -> unit:\n\
    \    match write_file(\"out.txt\", declassify(API_KEY, \"test\", \"self\")):\n\
    \        case Ok(_):\n\
    \            unit\n\
    \        case Err(_):\n\
    \            unit";
  expect_error "http path with attribute-secret value" "E_SECRET_PUBLIC"
    "from std_net import http_get\n\n\
     #[data(secret)]\n\
     API_KEY = \"x\"\n\n\
     def main() -> unit:\n\
    \    match http_get(\"example.com\", 80, \"/\" + API_KEY):\n\
    \        case Ok(_):\n\
    \            unit\n\
    \        case Err(_):\n\
    \            unit";
  expect_error "labeled value passed to generic function" "E_IFC"
    "from std_security import secret\n\n\
     def identity[T](value: T) -> T:\n\
    \    return value\n\n\
     def main() -> unit:\n\
    \    let _x = identity(secret(1))";
  expect_error "print_html rejects raw string" "E_TYPE_MISMATCH"
    "from std_io import print_html\n\n\
     def main() -> unit:\n\
    \    print_html(\"<b>x</b>\")";
  expect_error "process run under pure effect" "E_PURE_VIOLATION"
    "#[effect(pure)]\n\n\
     from std_process import command, run\n\n\
     def main() -> unit:\n\
    \    match command(\"/bin/echo\", []):\n\
    \        case Ok(cmd):\n\
    \            match run(cmd):\n\
    \                case Ok(_):\n\
    \                    unit\n\
    \                case Err(_):\n\
    \                    unit\n\
    \        case Err(_):\n\
    \            unit";
  check_ok "write_file partial application"
    "from std_fs import write_file, FsError\n\n\
     def main() -> unit:\n\
    \    let write = write_file(\"x\")\n\
    \    match write(\"y\"):\n\
    \        case Ok(_):\n\
    \            unit\n\
    \        case Err(_):\n\
    \            unit";
  let directory = Filename.temp_file "pia-primitives" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let data_path = Filename.concat directory "data.txt" in
  let input_path = Filename.concat directory "input.txt" in
  let write_text path contents =
    let channel = open_out_bin path in
    Fun.protect
      ~finally:(fun () -> close_out_noerr channel)
      (fun () -> output_string channel contents)
  in
  write_text input_path "typed line\n";
  let source_name = Filename.concat directory "primitives.pia" in
  let source =
    {pia|
#[expose(main)]

from std_io import print, read_line
from std_fs import read_file, write_file, FsError
from std_env import get_env
from std_time import now_unix
from std_rng import random_int

def main() -> unit:
    match write_file("__DATA__", "hello io"):
        case Ok(_):
            print("write ok")
        case Err(_):
            assert(false)
    match read_file("__DATA__"):
        case Ok(content):
            assert(content == "hello io")
        case Err(_):
            assert(false)
    match read_file("__MISSING__"):
        case Ok(_):
            assert(false)
        case Err(_):
            unit
    assert(get_env("PIA_TEST_ENV") == Some("present"))
    assert(get_env("PIA_TEST_ENV_ABSENT_X") == None)
    assert(now_unix() > 0)
    let mut index = 0
    while index < 50:
        let value = random_int(1, 6)
        assert(value >= 1 and value <= 6)
        index = index + 1
    match read_line():
        case Some(line):
            print(line)
        case None:
            assert(false)
|pia}
  in
  let replace_all needle replacement haystack =
    let needle_length = String.length needle in
    let rec loop index accumulated =
      if index + needle_length > String.length haystack then
        String.concat ""
          (List.rev
             (String.sub haystack index (String.length haystack - index)
             :: accumulated))
      else if String.sub haystack index needle_length = needle then
        loop (index + needle_length) (replacement :: accumulated)
      else loop (index + 1) (String.sub haystack index 1 :: accumulated)
    in
    loop 0 []
  in
  let source =
    source
    |> replace_all "__DATA__" data_path
    |> replace_all "__MISSING__" (Filename.concat directory "missing.txt")
  in
  (match
     Pia.build_source ~source_name ~contents:source ~options:snippet_options ()
   with
  | Error diagnostics ->
      check "gated primitives build" false;
      prerr_endline (Diagnostic.render_all diagnostics)
  | Ok artifact ->
      check "gated primitives build" (Sys.file_exists artifact);
      let log_path = artifact ^ ".test.log" in
      let command =
        "PIA_TEST_ENV=present " ^ Filename.quote artifact ^ " < "
        ^ Filename.quote input_path ^ " > " ^ Filename.quote log_path ^ " 2>&1"
      in
      let status = Sys.command command in
      let output =
        let channel = open_in_bin log_path in
        Fun.protect
          ~finally:(fun () -> close_in_noerr channel)
          (fun () -> really_input_string channel (in_channel_length channel))
      in
      check "gated primitives run" (status = 0);
      check "gated primitives output"
        (string_contains output "write ok"
        && string_contains output "typed line"));
  let argv_source_name = Filename.concat directory "argv.pia" in
  let argv_source =
    {pia|
#[expose(main)]

from std_io import print

def main(argv: list[str]) -> unit:
    print(argv)
|pia}
  in
  (match
     Pia.build_source ~source_name:argv_source_name ~contents:argv_source
       ~options:snippet_options ()
   with
  | Error diagnostics ->
      check "argv main builds" false;
      prerr_endline (Diagnostic.render_all diagnostics)
  | Ok artifact ->
      let log_path = artifact ^ ".test.log" in
      let status =
        Sys.command
          (Filename.quote artifact ^ " hello world > " ^ Filename.quote log_path
         ^ " 2>&1")
      in
      let output =
        let channel = open_in_bin log_path in
        Fun.protect
          ~finally:(fun () -> close_in_noerr channel)
          (fun () -> really_input_string channel (in_channel_length channel))
      in
      check "argv main runs" (status = 0);
      check_string "argv main output" "[hello, world]\n" output);
  (* `main -> int` is the process exit code, with or without argv. *)
  let exit_status_of source_name source =
    match
      Pia.build_source ~source_name ~contents:source ~options:snippet_options ()
    with
    | Error diagnostics ->
        prerr_endline (Diagnostic.render_all diagnostics);
        -1
    | Ok artifact ->
        (* Sys.command returns the decoded exit code (negative
           when the child was killed by a signal). *)
        Sys.command (Filename.quote artifact)
  in
  check "main -> int exit code"
    (exit_status_of
       (Filename.concat directory "exit-code.pia")
       "def main() -> int:\n    return 3\n"
    = 3);
  check "argv main -> int exit code"
    (exit_status_of
       (Filename.concat directory "argv-exit-code.pia")
       "def main(argv: list[str]) -> int:\n    return len(argv)\n"
    = 0);
  match
    Pia.build_source
      ~source_name:(Filename.concat directory "bad-main.pia")
      ~contents:"def main() -> str:\n    return \"x\"\n"
      ~options:snippet_options ()
  with
  | Error diagnostics ->
      check "main returning str rejected"
        (List.exists
           (fun diagnostic -> diagnostic.Diagnostic.code = "E_TYPE_RETURN")
           diagnostics)
  | Ok _ -> check "main returning str rejected" false

let test_dap_protocol () =
  let project_root =
    match Sys.getenv_opt "DUNE_SOURCEROOT" with
    | Some root -> root
    | None -> Sys.getcwd ()
  in
  let executable = Filename.concat project_root "_build/default/bin/main.exe" in
  let python_ok = Sys.command "command -v python3 >/dev/null 2>&1" = 0 in
  if not python_ok then
    check "pia debug dap (python3 unavailable, skipped)" true
  else
    let log_path = Filename.temp_file "pia-dap-test" ".log" in
    let status =
      Sys.command
        ("timeout 300 python3 "
        ^ Filename.quote (Filename.concat project_root "tests/dap_test.py")
        ^ " " ^ Filename.quote executable ^ " > " ^ Filename.quote log_path
        ^ " 2>&1")
    in
    let output =
      try
        let channel = open_in_bin log_path in
        let contents =
          Fun.protect
            ~finally:(fun () -> close_in_noerr channel)
            (fun () -> really_input_string channel (in_channel_length channel))
        in
        contents
      with Sys_error _ -> ""
    in
    (try Sys.remove log_path with Sys_error _ -> ());
    check "pia debug dap breakpoint stack output termination"
      (status = 0 && string_contains output "DAP_TEST_OK");
    if status <> 0 then prerr_endline output

let test_lsp_protocol () =
  let project_root =
    match Sys.getenv_opt "DUNE_SOURCEROOT" with
    | Some root -> root
    | None -> Sys.getcwd ()
  in
  let executable = Filename.concat project_root "_build/default/bin/main.exe" in
  let directory = Filename.temp_file "pia-lsp" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let write_text path contents =
    let channel = open_out_bin path in
    Fun.protect
      ~finally:(fun () -> close_out_noerr channel)
      (fun () -> output_string channel contents)
  in
  let helper_source =
    "#[expose(add, Config)]\n\n\
     record Config:\n\
    \    host: str\n\
    \    port: int = 443\n\n\
     def add(left: int, right: int) -> int:\n\
    \    return left + right\n"
  in
  let helper_path = Filename.concat directory "helper.pia" in
  write_text helper_path helper_source;
  let main_source =
    "from std_io import print\n\
     from helper import add, Config\n\n\
     module Math:\n\
    \    #[expose(inc)]\n\n\
    \    def inc(value: int) -> int:\n\
    \        return value + 1\n\n\
     def main() -> unit:\n\
    \    let cfg = Config(host=\"example\")\n\
    \    print(add(1, 2))\n\
    \    print(Math.inc(41))\n\
    \    print(cfg.host)\n"
  in
  let main_path = Filename.concat directory "main.pia" in
  write_text main_path main_source;
  let uri = "file://" ^ main_path in
  let bad_uri = "file://" ^ Filename.concat directory "bad.pia" in
  let actions_source =
    "from std_io import print, eprint\n\n\
     def main() -> unit:\n\
    \    print(\"x\")   \n"
  in
  let actions_path = Filename.concat directory "actions.pia" in
  write_text actions_path actions_source;
  let actions_uri = "file://" ^ actions_path in
  let bad_source = "def main() -> int:\n    return \"x\"\n" in
  let frame payload =
    Printf.sprintf "Content-Length: %d\r\n\r\n%s" (String.length payload)
      payload
  in
  let json_escape value =
    let buffer = Buffer.create (String.length value) in
    String.iter
      (fun c ->
        match c with
        | '"' -> Buffer.add_string buffer "\\\""
        | '\\' -> Buffer.add_string buffer "\\\\"
        | '\n' -> Buffer.add_string buffer "\\n"
        | '\r' -> Buffer.add_string buffer "\\r"
        | '\t' -> Buffer.add_string buffer "\\t"
        | c -> Buffer.add_char buffer c)
      value;
    Buffer.contents buffer
  in
  let request id method_name params =
    frame
      (Printf.sprintf
         "{\"jsonrpc\":\"2.0\",\"id\":%d,\"method\":\"%s\",\"params\":%s}" id
         method_name params)
  in
  let notification method_name params =
    frame
      (Printf.sprintf "{\"jsonrpc\":\"2.0\",\"method\":\"%s\",\"params\":%s}"
         method_name params)
  in
  let messages =
    [
      frame
        "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{}}";
      notification "textDocument/didOpen"
        (Printf.sprintf
           "{\"textDocument\":{\"uri\":\"%s\",\"languageId\":\"pia\",\"version\":1,\"text\":\"%s\"}}"
           uri (json_escape main_source));
      notification "textDocument/didOpen"
        (Printf.sprintf
           "{\"textDocument\":{\"uri\":\"%s\",\"languageId\":\"pia\",\"version\":1,\"text\":\"%s\"}}"
           bad_uri (json_escape bad_source));
      notification "textDocument/didOpen"
        (Printf.sprintf
           "{\"textDocument\":{\"uri\":\"%s\",\"languageId\":\"pia\",\"version\":1,\"text\":\"%s\"}}"
           actions_uri
           (json_escape actions_source));
      (* Incremental edit: replace `"x"` with `1`, fixing the document. *)
      notification "textDocument/didChange"
        (Printf.sprintf
           "{\"textDocument\":{\"uri\":\"%s\",\"version\":2},\"contentChanges\":[{\"range\":{\"start\":{\"line\":1,\"character\":11},\"end\":{\"line\":1,\"character\":14}},\"text\":\"1\"}]}"
           bad_uri);
      (* A stale version must not be applied. *)
      notification "textDocument/didChange"
        (Printf.sprintf
           "{\"textDocument\":{\"uri\":\"%s\",\"version\":1},\"contentChanges\":[{\"range\":{\"start\":{\"line\":1,\"character\":11},\"end\":{\"line\":1,\"character\":12}},\"text\":\"2\"}]}"
           bad_uri);
      request 2 "textDocument/completion"
        (Printf.sprintf
           "{\"textDocument\":{\"uri\":\"%s\"},\"position\":{\"line\":11,\"character\":12}}"
           uri);
      request 3 "textDocument/completion"
        (Printf.sprintf
           "{\"textDocument\":{\"uri\":\"%s\"},\"position\":{\"line\":12,\"character\":15}}"
           uri);
      request 4 "textDocument/completion"
        (Printf.sprintf
           "{\"textDocument\":{\"uri\":\"%s\"},\"position\":{\"line\":13,\"character\":14}}"
           uri);
      request 5 "textDocument/completion"
        (Printf.sprintf
           "{\"textDocument\":{\"uri\":\"%s\"},\"position\":{\"line\":2,\"character\":0}}"
           uri);
      request 6 "textDocument/hover"
        (Printf.sprintf
           "{\"textDocument\":{\"uri\":\"%s\"},\"position\":{\"line\":11,\"character\":11}}"
           uri);
      request 7 "textDocument/definition"
        (Printf.sprintf
           "{\"textDocument\":{\"uri\":\"%s\"},\"position\":{\"line\":11,\"character\":11}}"
           uri);
      request 8 "textDocument/signatureHelp"
        (Printf.sprintf
           "{\"textDocument\":{\"uri\":\"%s\"},\"position\":{\"line\":11,\"character\":17}}"
           uri);
      request 10 "textDocument/documentSymbol"
        (Printf.sprintf "{\"textDocument\":{\"uri\":\"%s\"}}" uri);
      request 11 "textDocument/references"
        (Printf.sprintf
           "{\"textDocument\":{\"uri\":\"%s\"},\"position\":{\"line\":11,\"character\":11},\"context\":{\"includeDeclaration\":false}}"
           uri);
      request 12 "textDocument/rename"
        (Printf.sprintf
           "{\"textDocument\":{\"uri\":\"%s\"},\"position\":{\"line\":11,\"character\":11},\"newName\":\"sum\"}"
           uri);
      request 13 "textDocument/formatting"
        (Printf.sprintf
           "{\"textDocument\":{\"uri\":\"%s\"},\"options\":{\"tabSize\":4,\"insertSpaces\":true}}"
           bad_uri);
      request 14 "textDocument/codeAction"
        (Printf.sprintf
           "{\"textDocument\":{\"uri\":\"%s\"},\"range\":{\"start\":{\"line\":0,\"character\":0},\"end\":{\"line\":0,\"character\":31}},\"context\":{\"diagnostics\":[],\"only\":[\"quickfix\"]}}"
           actions_uri);
      request 15 "textDocument/codeAction"
        (Printf.sprintf
           "{\"textDocument\":{\"uri\":\"%s\"},\"range\":{\"start\":{\"line\":0,\"character\":0},\"end\":{\"line\":3,\"character\":4}},\"context\":{\"diagnostics\":[]}}"
           actions_uri);
      frame
        "{\"jsonrpc\":\"2.0\",\"id\":9,\"method\":\"shutdown\",\"params\":null}";
      frame "{\"jsonrpc\":\"2.0\",\"method\":\"exit\"}";
    ]
  in
  let input_path = Filename.temp_file "pia-lsp-input" ".txt" in
  let output_path = Filename.temp_file "pia-lsp-output" ".txt" in
  write_text input_path (String.concat "" messages);
  let status =
    Sys.command
      (Filename.quote executable ^ " lsp < " ^ Filename.quote input_path ^ " > "
     ^ Filename.quote output_path ^ " 2>&1")
  in
  let output =
    let channel = open_in_bin output_path in
    Fun.protect
      ~finally:(fun () -> close_in_noerr channel)
      (fun () -> really_input_string channel (in_channel_length channel))
  in
  (try Sys.remove input_path with Sys_error _ -> ());
  (try Sys.remove output_path with Sys_error _ -> ());
  (try Sys.remove main_path with Sys_error _ -> ());
  (try Sys.remove helper_path with Sys_error _ -> ());
  (try Sys.remove actions_path with Sys_error _ -> ());
  (try Sys.rmdir directory with Sys_error _ -> ());
  check "pia lsp initialize and shutdown lifecycle"
    (status = 0
    && string_contains output
         "\"textDocumentSync\":{\"openClose\":true,\"change\":2"
    && string_contains output "\"definitionProvider\":true"
    && string_contains output "\"signatureHelpProvider\"");
  check "pia lsp publishes checker diagnostics on open"
    (string_contains output "E_TYPE_MISMATCH");
  check "pia lsp incremental sync clears diagnostics and ignores stale versions"
    (string_contains output "\"diagnostics\":[]");
  check "pia lsp hover returns resolved cross-module signature"
    (string_contains output "def add(left: int, right: int) -> int"
    && string_contains output "from `helper`");
  check "pia lsp completion resolves imported signatures"
    (string_contains output "\"label\":\"add\""
    && string_contains output "def add(left: int, right: int) -> int");
  check "pia lsp completion offers submodule members"
    (string_contains output "\"label\":\"inc\"");
  check "pia lsp completion offers record fields after dot"
    (string_contains output "\"label\":\"host\""
    && string_contains output "\"label\":\"port\"");
  check "pia lsp completion lists keywords at empty prefix"
    (string_contains output "\"label\":\"def\"");
  check "pia lsp definition jumps to the imported declaration file"
    (string_contains output "helper.pia"
    && string_contains output "\"start\":{\"line\":6");
  check "pia lsp signature help tracks the active parameter"
    (string_contains output "\"activeParameter\":1"
    && string_contains output "\"label\":\"left: int\"");
  check "pia lsp documentSymbol lists top-level declarations"
    (string_contains output "\"name\":\"main\""
    && string_contains output "\"selectionRange\"");
  check "pia lsp references finds occurrences in the document"
    (string_contains output "\"id\":11" && string_contains output "\"line\":11");
  check "pia lsp rename edits all document occurrences"
    (string_contains output "\"newText\":\"sum\"");
  check "pia lsp formatting returns no edits for formatted source"
    (string_contains output "\"id\":13,\"result\":[]");
  let slice_between start_marker end_marker =
    let find_from haystack needle from_index =
      let needle_length = String.length needle in
      let rec loop index =
        if index + needle_length > String.length haystack then None
        else if String.sub haystack index needle_length = needle then Some index
        else loop (index + 1)
      in
      loop from_index
    in
    match find_from output start_marker 0 with
    | None -> ""
    | Some start -> (
        let available =
          String.sub output start (String.length output - start)
        in
        match find_from available end_marker (String.length start_marker) with
        | None -> available
        | Some stop -> String.sub available 0 stop)
  in
  let code_action_quickfix = slice_between "\"id\":14" "\"id\":15" in
  let code_action_all = slice_between "\"id\":15" "\"id\":9" in
  check "pia lsp codeAction offers remove-unused-import quickfix"
    (string_contains code_action_quickfix "Remove unused import `eprint`"
    && string_contains code_action_quickfix
         "\"newText\":\"from std_io import print\""
    && not (string_contains code_action_quickfix "Format document"));
  check "pia lsp codeAction offers format source action"
    (string_contains code_action_all "\"title\":\"Format document\""
    && string_contains code_action_all "\"kind\":\"source.format\"")

let test_gc_stress () =
  let directory = Filename.temp_file "pia-gc" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "gc.pia" in
  let source =
    {pia|
#[expose(main)]

from std_io import print

let numbers = [10, 20, 30]

record Node:
    value: int
    next: option[Node]

def main() -> unit:
    let mut total = 0
    let mut index = 0
    while index < 400000:
        let xs = [index, index + 1, index + 2]
        let text = f"garbage-{index}-padding-padding-padding"
        assert(len(text) > 0)
        total = total + xs[0]
        index = index + 1
    assert(total == 79999800000)
    assert(numbers[1] == 20)
    let mut node = Node(value=7, next=None)
    node.next = Some(node)
    let read_value = fn(extra: int): extra + node.value
    let mut rounds = 0
    while rounds < 200000:
        let junk = f"junk-{rounds}-more-padding-to-allocate"
        assert(len(junk) > 0)
        rounds = rounds + 1
    match node.next:
        case Some(inner):
            assert(read_value(inner.value) == 14)
        case None:
            assert(false)
    print("gc ok")
|pia}
  in
  (match
     Pia.build_source ~source_name ~contents:source ~options:snippet_options ()
   with
  | Error diagnostics ->
      check "gc stress builds" false;
      prerr_endline (Diagnostic.render_all diagnostics)
  | Ok artifact ->
      let log_path = artifact ^ ".test.log" in
      let status =
        Sys.command
          (Filename.quote artifact ^ " > " ^ Filename.quote log_path ^ " 2>&1")
      in
      let output =
        let channel = open_in_bin log_path in
        Fun.protect
          ~finally:(fun () -> close_in_noerr channel)
          (fun () -> really_input_string channel (in_channel_length channel))
      in
      check "gc stress runs" (status = 0);
      check_string "gc stress output" "gc ok\n" output);
  (* Task/channel tables grow dynamically: sequential spawns and
     channel creation well past the former fixed caps (1024 tasks,
     256 channels) must keep working in a long-lived program. *)
  let caps_source_name = Filename.concat directory "caps.pia" in
  let caps_source =
    {pia|
#[expose(main)]

from std_io import print

def main() -> unit:
    let mut total = 0
    let mut index = 0
    while index < 1500:
        let future = spawn_value(fn() -> int: 1)
        total = total + await(future)
        index = index + 1
    assert(total == 1500)
    let mut last: channel[int] = channel()
    let mut created = 0
    while created < 300:
        last = channel()
        created = created + 1
    send(last, 99)
    match recv(last):
        case Some(value):
            assert(value == 99)
        case None:
            assert(false)
    print("caps ok")
|pia}
  in
  (match
     Pia.build_source ~source_name:caps_source_name ~contents:caps_source
       ~options:snippet_options ()
   with
  | Error diagnostics ->
      check "task/channel caps build" false;
      prerr_endline (Diagnostic.render_all diagnostics)
  | Ok artifact ->
      let log_path = artifact ^ ".test.log" in
      let status =
        Sys.command
          (Filename.quote artifact ^ " > " ^ Filename.quote log_path ^ " 2>&1")
      in
      let output =
        let channel = open_in_bin log_path in
        Fun.protect
          ~finally:(fun () -> close_in_noerr channel)
          (fun () -> really_input_string channel (in_channel_length channel))
      in
      check "task/channel caps run past former fixed tables" (status = 0);
      check_string "task/channel caps output" "caps ok\n" output);
  (* An uncaught raise inside a spawned task fails the task, not
     the process: scope exit joins it silently, while await
     surfaces the failure as a runtime error at the await point. *)
  let run_caps_program name source =
    let source_name = Filename.concat directory name in
    match
      Pia.build_source ~source_name ~contents:source ~options:snippet_options ()
    with
    | Error diagnostics ->
        prerr_endline (Diagnostic.render_all diagnostics);
        (-1, "")
    | Ok artifact ->
        let log_path = artifact ^ ".test.log" in
        let status =
          Sys.command
            (Filename.quote artifact ^ " > " ^ Filename.quote log_path ^ " 2>&1")
        in
        let output =
          let channel = open_in_bin log_path in
          Fun.protect
            ~finally:(fun () -> close_in_noerr channel)
            (fun () -> really_input_string channel (in_channel_length channel))
        in
        (status, output)
  in
  let scope_status, scope_output =
    run_caps_program "raise-scope.pia"
      {pia|
#[expose(main)]

from std_io import print

exception Boom(str)

def failer() -> unit:
    raise Boom("kaboom")

def main() -> unit:
    spawn_scope:
        spawn(fn() -> unit: failer())
        let fine = spawn_value(fn() -> int: 5)
        print(await(fine))
    print("survived scope")
|pia}
  in
  check "raise in spawned task does not kill process at scope exit"
    (scope_status = 0 && string_contains scope_output "survived scope");
  let await_status, await_output =
    run_caps_program "raise-await.pia"
      {pia|
#[expose(main)]

from std_io import print

exception Boom(str)

def failer() -> int:
    raise Boom("kaboom")

def main() -> unit:
    let doomed = spawn_value(fn() -> int: failer())
    print("spawned")
    print(await(doomed))
    print("unreachable")
|pia}
  in
  check "await on failed task fails with task failed"
    (await_status <> 0
    && string_contains await_output "spawned"
    && string_contains await_output "task failed"
    && not (string_contains await_output "unreachable"));
  let loops_status, loops_output =
    run_caps_program "loops.pia"
      {pia|
#[expose(main)]

from std_io import print

def main() -> unit:
    let mut total = 0
    let mut i = 0
    while i < 20:
        i = i + 1
        if i == 3:
            continue
        if i > 6:
            break
        total = total + i
    print(total)
    let mut sum = 0
    for x in [10, 20, 30, 40]:
        if x == 30:
            break
        sum = sum + x
    print(sum)
    for y in [1, 2, 3]:
        if y == 2:
            continue
        print(y)
|pia}
  in
  check "break and continue in while and for loops"
    (loops_status = 0 && String.equal loops_output "18\n30\n1\n3\n");
  let bt_status, bt_output =
    run_caps_program "backtrace.pia"
      {pia|
#[expose(main)]

from std_io import print

def inner(x: int) -> int:
    let a = x + 1
    let b = a * 3
    let c = b - x
    let d = c * 2 + a
    if d > 1000000:
        return d
    return d / (x - x)

def middle(x: int) -> int:
    return inner(x + 1) + 1

def main() -> unit:
    print(middle(21))
|pia}
  in
  let bounded_status, bounded_output =
    run_caps_program "bounded.pia"
      {pia|
#[expose(main)]

from std_io import print

def produce(ch: channel[int]) -> unit:
    send(ch, 1)
    send(ch, 2)
    send(ch, 3)
    close(ch)

def main() -> unit:
    let ch: channel[int] = channel_with_capacity(1)
    let producer = spawn(fn() -> unit: produce(ch))
    match recv_blocking(ch):
        case Some(v):
            print(v)
        case None:
            print(0)
    match recv_blocking(ch):
        case Some(v):
            print(v)
        case None:
            print(0)
    match recv_blocking(ch):
        case Some(v):
            print(v)
        case None:
            print(0)
    block_on(producer)
|pia}
  in
  check "bounded channel applies backpressure in order"
    (bounded_status = 0 && String.equal bounded_output "1\n2\n3\n");
  let tail_status, tail_output =
    run_caps_program "tailcall.pia"
      {pia|
#[expose(main)]

from std_io import print

def countdown(n: int, acc: int) -> int:
    if n == 0:
        return acc
    return countdown(n - 1, acc + n)

def sum_down(n: int) -> int:
    if n == 0:
        return 0
    return n + sum_down(n - 1)

def main() -> unit:
    print(countdown(1000000, 0))
    print(sum_down(500))
|pia}
  in
  check "self tail calls run in constant stack"
    (tail_status = 0 && String.equal tail_output "500000500000\n125250\n");
  let stack_status, stack_output =
    run_caps_program "stack-overflow.pia"
      {pia|
#[expose(main)]

def boom(n: int) -> int:
    return boom(n + 1) + 1

def main() -> int:
    return boom(0)
|pia}
  in
  check "unbounded recursion fails cleanly at the stack bound"
    (stack_status <> 0 && stack_status <> -1
     && string_contains stack_output "call stack overflow");
  check "runtime failure prints backtrace with Pia function names"
    (bt_status <> 0
    && string_contains bt_output "backtrace:"
    && string_contains bt_output "::inner"
    && string_contains bt_output "::middle"
    && string_contains bt_output "::main")

let test_contract_roundtrip () =
  (* generate -> load (as importer) -> regenerate must be stable:
     catches drift between checked_type_name rendering and the
     loader's parse_rendered_type reconstruction. *)
  let directory = Filename.temp_file "pia-roundtrip" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let write_text path contents =
    let channel = open_out_bin path in
    Fun.protect
      ~finally:(fun () -> close_out_noerr channel)
      (fun () -> output_string channel contents)
  in
  let dep_path = Filename.concat directory "roundtrip.pia" in
  let dep_source =
    {pia|
#[expose(Config, Shape, One, Pair, identity, describe, apply_twice, read_it, shout_config)]

from std_fs import read_file, FsError

record Config:
    host: str
    port: int = 443
    tags: list[str] = []

enum Shape:
    Empty
    One(value: int)
    Named(name: str, score: float)

record Pair[A, B]:
    first: A
    second: B

exception Oops(code: int, message: str)

trait Shout:
    def shout(value: Self) -> str

impl Shout for Config:
    def shout(value: Config) -> str:
        return value.host

def identity[T](value: T) -> T:
    return value

def describe(shape: Shape) -> str:
    match shape:
        case Empty:
            return "empty"
        case One(value):
            return to_str(value)
        case Named(name, _score):
            return name

def apply_twice(f: int -> int, value: int) -> int:
    return f(f(value))

def shout_config(value: Config) -> str:
    return shout(value)

#[cap(fs)]
#[effect(fs)]
def read_it(path: str) -> result[str, FsError]:
    return read_file(path)
|pia}
  in
  write_text dep_path dep_source;
  let rendered1 =
    match
      Pia.contract_source ~source_name:dep_path ~contents:dep_source
        ~options:snippet_options ()
    with
    | Error diagnostics ->
        check "contract roundtrip: generation" false;
        prerr_endline (Diagnostic.render_all diagnostics);
        ""
    | Ok rendered -> rendered
  in
  check "contract roundtrip: generation" (rendered1 <> "");
  write_text (Filename.concat directory "roundtrip.piai") rendered1;
  Sys.remove dep_path;
  let main_path = Filename.concat directory "main.pia" in
  let main_source =
    {pia|
from std_io import print
from roundtrip import Config, Shape, One, describe, shout_config

def main() -> unit:
    let cfg = Config(host="h")
    let s = One(value=1)
    print(describe(s) + shout_config(cfg))
|pia}
  in
  write_text main_path main_source;
  let strip_hashes json =
    let rec go = function
      | Pia.Json.Obj fields ->
          Pia.Json.Obj
            (List.filter_map
               (fun (key, value) ->
                 if key = "hash" || key = "origin" then None
                 else Some (key, go value))
               fields)
      | Pia.Json.Arr items -> Pia.Json.Arr (List.map go items)
      | other -> other
    in
    go json
  in
  match
    Pia.check_source_checked ~source_name:main_path ~contents:main_source
      ~options:snippet_options ()
  with
  | Error diagnostics ->
      check "contract roundtrip: importer checks against contract" false;
      prerr_endline (Diagnostic.render_all diagnostics)
  | Ok checked -> (
      check "contract roundtrip: importer checks against contract" true;
      match
        List.find_opt
          (fun (m : Pia__Checker.checked_module) ->
            m.Pia__Checker.checked_module_name = "roundtrip")
          checked.Pia__Checker.modules
      with
      | None -> check "contract roundtrip: module present after load" false
      | Some contract_module ->
          let rendered2 =
            Pia__Contract.generate ~registry:checked.Pia__Checker.registry
              ~checked_modules:checked.Pia__Checker.modules contract_module
          in
          let normalize text =
            Pia.Json.render (strip_hashes (Pia.Json.parse text))
          in
          let equal = normalize rendered1 = normalize rendered2 in
          check "contract roundtrip: generate-load-regenerate identical" equal;
          if not equal then (
            prerr_endline "--- original ---";
            prerr_endline (normalize rendered1);
            prerr_endline "--- regenerated ---";
            prerr_endline (normalize rendered2)))

let test_piai_consumable () =
  let directory = Filename.temp_file "pia-piai" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let write_text path contents =
    let channel = open_out_bin path in
    Fun.protect
      ~finally:(fun () -> close_out_noerr channel)
      (fun () -> output_string channel contents)
  in
  let dep_path = Filename.concat directory "dep.pia" in
  let dep_source =
    {pia|
#[expose(Config, Shape, One, make_config, describe, read_it)]
from std_fs import read_file, FsError

record Config:
    host: str
    port: int = 443

enum Shape:
    Empty
    One(int)

def make_config(host: str) -> Config:
    return Config(host=host)

def describe(shape: Shape) -> str:
    match shape:
        case Empty:
            return "empty"
        case One(value):
            return to_str(value)

#[cap(fs)]
#[effect(fs)]
def read_it(path: str) -> result[str, FsError]:
    return read_file(path)
|pia}
  in
  write_text dep_path dep_source;
  (match
     Pia.contract_source ~source_name:dep_path ~contents:dep_source
       ~options:snippet_options ()
   with
  | Error diagnostics ->
      check "piai consumable: contract generation" false;
      prerr_endline (Diagnostic.render_all diagnostics)
  | Ok rendered ->
      check "piai consumable: contract generation" true;
      write_text (Filename.concat directory "dep.piai") rendered);
  Sys.remove dep_path;
  let main_path = Filename.concat directory "main.pia" in
  let main_source =
    {pia|
from dep import Config, Shape, One, make_config, describe

def f(shape: Shape) -> str:
    match shape:
        case One(value):
            return describe(shape)
        case _:
            return "other"

def main() -> unit:
    let cfg: Config = make_config("example.com")
    let text = f(One(3))
    unit
|pia}
  in
  write_text main_path main_source;
  (match
     Pia.check_source ~source_name:main_path ~contents:main_source
       ~options:snippet_options ()
   with
  | Ok () -> check "piai consumable: check against contract only" true
  | Error diagnostics ->
      check "piai consumable: check against contract only" false;
      prerr_endline (Diagnostic.render_all diagnostics));
  let bad_source =
    "from dep import make_config\n\n\
     def main() -> unit:\n\
    \    let cfg = make_config(123)\n\
    \    unit\n"
  in
  (match
     Pia.check_source ~source_name:main_path ~contents:bad_source
       ~options:snippet_options ()
   with
  | Ok () -> check "piai consumable: type error through contract" false
  | Error diagnostics ->
      check "piai consumable: type error through contract"
        (List.exists
           (fun diagnostic -> diagnostic.Diagnostic.code = "E_TYPE_MISMATCH")
           diagnostics));
  let pure_source =
    "#[expose(main)]\n\
     #[effect(pure)]\n\
     from dep import read_it\n\n\
     def main() -> unit:\n\
    \    match read_it(\"x\"):\n\
    \        case Ok(_):\n\
    \            unit\n\
    \        case Err(_):\n\
    \            unit\n"
  in
  (match
     Pia.check_source ~source_name:main_path ~contents:pure_source
       ~options:snippet_options ()
   with
  | Ok () -> check "piai consumable: contract caps enforced" false
  | Error diagnostics ->
      check "piai consumable: contract caps enforced"
        (List.exists
           (fun diagnostic -> diagnostic.Diagnostic.code = "E_PURE_VIOLATION")
           diagnostics));
  match
    Pia.build_source ~source_name:main_path ~contents:main_source
      ~options:snippet_options ()
  with
  | Ok _ -> check "piai consumable: build rejected check-only" false
  | Error diagnostics ->
      check "piai consumable: build rejected check-only"
        (List.exists
           (fun diagnostic -> diagnostic.Diagnostic.code = "E_BUILD")
           diagnostics)

let test_piai_signing () =
  let directory = Filename.temp_file "pia-piai-sign" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let write_text path contents =
    let channel = open_out_bin path in
    Fun.protect
      ~finally:(fun () -> close_out_noerr channel)
      (fun () -> output_string channel contents)
  in
  let _read_text path =
    let channel = open_in_bin path in
    Fun.protect
      ~finally:(fun () -> close_in_noerr channel)
      (fun () -> really_input_string channel (in_channel_length channel))
  in
  let from_hex text =
    let nibble c =
      let code = Char.code c in
      if c >= '0' && c <= '9' then code - 48
      else if c >= 'a' && c <= 'f' then code - 87
      else failwith "test: bad hex"
    in
    let bytes = Bytes.create (String.length text / 2) in
    for i = 0 to Bytes.length bytes - 1 do
      Bytes.set bytes i
        (Char.chr ((nibble text.[i * 2] * 16) + nibble text.[(i * 2) + 1]))
    done;
    Bytes.to_string bytes
  in
  let seed_hex =
    "9d61b19deffd5a60ba844af492ec2cc44449c5697b326919703bac031cae7f60"
  in
  let pubkey_hex =
    "d75a980182b10ab7d54bfed3c964073a0ee172f3daa62325af021a68f707511a"
  in
  let key_id = String.sub (Pia__Sha256.hex (from_hex pubkey_hex)) 0 16 in
  let seed_path = Filename.concat directory "sign.seed" in
  write_text seed_path (seed_hex ^ "\n");
  let roots_path = Filename.concat directory "roots.txt" in
  write_text roots_path (key_id ^ " " ^ pubkey_hex ^ "\n");
  let dep_path = Filename.concat directory "dep.pia" in
  let dep_source =
    {pia|
#[expose(answer)]

def answer() -> int:
    return 42
|pia}
  in
  write_text dep_path dep_source;
  let signed_options =
    { snippet_options with Pia__Check_session.sign_key_path = Some seed_path }
  in
  let signed_contract =
    match
      Pia.contract_source ~source_name:dep_path ~contents:dep_source
        ~options:signed_options ()
    with
    | Error diagnostics ->
        check "piai signing: signed contract generation" false;
        prerr_endline (Diagnostic.render_all diagnostics);
        ""
    | Ok rendered ->
        check "piai signing: signed contract generation" true;
        rendered
  in
  let contract_path = Filename.concat directory "dep.piai" in
  write_text contract_path signed_contract;
  Sys.remove dep_path;
  let main_path = Filename.concat directory "main.pia" in
  let main_source =
    "from dep import answer\n\n\
     def main() -> unit:\n\
    \    let value = answer()\n\
    \    unit\n"
  in
  write_text main_path main_source;
  let with_trust roots revocations =
    {
      snippet_options with
      Pia__Check_session.trust_roots = roots;
      Pia__Check_session.trust_revocations = revocations;
    }
  in
  let expect_ok name options =
    match
      Pia.check_source ~source_name:main_path ~contents:main_source ~options ()
    with
    | Ok () -> check name true
    | Error diagnostics ->
        check name false;
        prerr_endline (Diagnostic.render_all diagnostics)
  in
  let expect_code name options code =
    match
      Pia.check_source ~source_name:main_path ~contents:main_source ~options ()
    with
    | Ok () -> check name false
    | Error diagnostics ->
        check name
          (List.exists
             (fun diagnostic -> diagnostic.Diagnostic.code = code)
             diagnostics)
  in
  expect_ok "piai signing: signed contract verifies with roots"
    (with_trust [ roots_path ] []);
  expect_ok "piai signing: signed contract loads without roots" snippet_options;
  let tampered_index =
    let needle = "\"signature\":\"" in
    let needle_length = String.length needle in
    let rec find index =
      if index + needle_length > String.length signed_contract then
        failwith
          "test: signed contract does not contain a `\"signature\":\"` field"
      else if String.sub signed_contract index needle_length = needle then
        index + needle_length
      else find (index + 1)
    in
    find 0
  in
  let tampered =
    let replacement =
      if signed_contract.[tampered_index] = '0' then '1' else '0'
    in
    String.sub signed_contract 0 tampered_index
    ^ String.make 1 replacement
    ^ String.sub signed_contract (tampered_index + 1)
        (String.length signed_contract - tampered_index - 1)
  in
  write_text contract_path tampered;
  expect_code "piai signing: tampered signature rejected"
    (with_trust [ roots_path ] [])
    "E_TRUST_SIGNATURE";
  write_text contract_path signed_contract;
  let revoke_path = Filename.concat directory "revoke.txt" in
  write_text revoke_path ("key " ^ key_id ^ "\n");
  expect_code "piai signing: revoked key rejected"
    (with_trust [ roots_path ] [ revoke_path ])
    "E_TRUST_REVOKED";
  let other_roots_path = Filename.concat directory "other-roots.txt" in
  write_text other_roots_path ("0000000000000000 " ^ pubkey_hex ^ "\n");
  expect_code "piai signing: untrusted key rejected"
    (with_trust [ other_roots_path ] [])
    "E_TRUST_UNTRUSTED_KEY";
  (match
     Pia.contract_source ~source_name:dep_path ~contents:dep_source
       ~options:snippet_options ()
   with
  | Ok unsigned -> write_text contract_path unsigned
  | Error _ -> ());
  expect_code "piai signing: unsigned contract rejected when roots configured"
    (with_trust [ roots_path ] [])
    "E_TRUST_UNSIGNED_CONTRACT";
  expect_ok
    "piai signing: unsigned contract loads without roots in default mode"
    snippet_options;
  expect_code
    "piai signing: unsigned contract rejected in strict mode without roots"
    { snippet_options with strict = true }
    "E_TRUST_UNSIGNED_CONTRACT";
  write_text contract_path signed_contract;
  expect_ok "piai signing: signed contract accepted in strict mode with roots"
    { (with_trust [ roots_path ] []) with Pia__Check_session.strict = true };
  expect_code
    "piai signing: signed contract rejected in strict mode without roots"
    { snippet_options with strict = true }
    "E_TRUST_UNSIGNED_CONTRACT"

let test_piai_linking () =
  let directory = Filename.temp_file "pia-piai-link" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let write_text path contents =
    let channel = open_out_bin path in
    Fun.protect
      ~finally:(fun () -> close_out_noerr channel)
      (fun () -> output_string channel contents)
  in
  let dep_path = Filename.concat directory "dep.pia" in
  let dep_source =
    {pia|
#[expose(Config, make_config, greeting)]

record Config:
    host: str
    port: int = 443

greeting = "hello from dep"

def make_config(host: str) -> Config:
    return Config(host=host)
|pia}
  in
  write_text dep_path dep_source;
  let object_options =
    { snippet_options with Pia__Check_session.emit_object = true }
  in
  let object_artifact =
    match
      Pia.build_source ~source_name:dep_path ~contents:dep_source
        ~options:object_options ()
    with
    | Ok artifact -> Some artifact
    | Error diagnostics ->
        check "piai linking: object build" false;
        prerr_endline (Diagnostic.render_all diagnostics);
        None
  in
  match object_artifact with
  | Some artifact -> (
      check "piai linking: object build"
        (Sys.file_exists artifact && Filename.check_suffix artifact ".o");
      write_text
        (Filename.concat directory "dep.piai")
        (match
           Pia.contract_source ~source_name:dep_path ~contents:dep_source
             ~options:snippet_options ()
         with
        | Ok rendered -> rendered
        | Error _ -> "");
      Sys.remove dep_path;
      let main_path = Filename.concat directory "main.pia" in
      let main_source =
        {pia|
#[expose(main)]
from std_io import print
from dep import Config, make_config, greeting

def main() -> unit:
    let cfg: Config = make_config("example.com")
    print(greeting)
    print(cfg.host)
    print(cfg.port)
|pia}
      in
      write_text main_path main_source;
      (match
         Pia.build_source ~source_name:main_path ~contents:main_source
           ~options:snippet_options ()
       with
      | Error diagnostics ->
          check "piai linking: separate build links" false;
          prerr_endline (Diagnostic.render_all diagnostics)
      | Ok artifact ->
          let log_path = artifact ^ ".test.log" in
          let status =
            Sys.command
              (Filename.quote artifact ^ " > " ^ Filename.quote log_path
             ^ " 2>&1")
          in
          let output =
            let channel = open_in_bin log_path in
            Fun.protect
              ~finally:(fun () -> close_in_noerr channel)
              (fun () ->
                really_input_string channel (in_channel_length channel))
          in
          check "piai linking: separate build links" (status = 0);
          check_string "piai linking: linked program output"
            "hello from dep\nexample.com\n443\n" output;
          Sys.remove artifact);
      Sys.remove artifact;
      match
        Pia.build_source ~source_name:main_path ~contents:main_source
          ~options:snippet_options ()
      with
      | Ok _ -> check "piai linking: missing object rejected" false
      | Error diagnostics ->
          check "piai linking: missing object rejected"
            (List.exists
               (fun diagnostic -> diagnostic.Diagnostic.code = "E_BUILD")
               diagnostics))
  | None -> ()

let test_piai_v2_linking () =
  let directory = Filename.temp_file "pia-piai-v2" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let write_text path contents =
    let channel = open_out_bin path in
    Fun.protect
      ~finally:(fun () -> close_out_noerr channel)
      (fun () -> output_string channel contents)
  in
  let dep_path = Filename.concat directory "dep.pia" in
  let dep_source =
    {pia|
#[expose(Boom, Render, render_it, defaulted)]

exception Boom(code: int)

trait Render:
    def render(value: Self) -> str

impl Render for int:
    def render(value: int) -> str:
        return "int:" + to_str(value)

def render_it[T](value: T) -> str where T: Render:
    return render(value)

def defaulted(x: int = 40 + 2) -> int:
    return x
|pia}
  in
  write_text dep_path dep_source;
  let object_options =
    { snippet_options with Pia__Check_session.emit_object = true }
  in
  match
    Pia.build_source ~source_name:dep_path ~contents:dep_source
      ~options:object_options ()
  with
  | Error diagnostics ->
      check "piai v2 linking: object build" false;
      prerr_endline (Diagnostic.render_all diagnostics)
  | Ok _artifact -> (
      check "piai v2 linking: object build" true;
      write_text
        (Filename.concat directory "dep.piai")
        (match
           Pia.contract_source ~source_name:dep_path ~contents:dep_source
             ~options:snippet_options ()
         with
        | Ok rendered -> rendered
        | Error _ -> "");
      Sys.remove dep_path;
      let main_path = Filename.concat directory "main.pia" in
      let main_source =
        {pia|
#[expose(main)]
from std_io import print
from dep import Boom, render_it, defaulted

def main() -> unit:
    print(render_it(41))
    print(defaulted())
    print(try:
        raise Boom(code=7)
    case Boom(code):
        code)
|pia}
      in
      write_text main_path main_source;
      (match
         Pia.check_source ~source_name:main_path ~contents:main_source
           ~options:snippet_options ()
       with
      | Ok () -> check "piai v2 linking: check against contract only" true
      | Error diagnostics ->
          check "piai v2 linking: check against contract only" false;
          prerr_endline (Diagnostic.render_all diagnostics));
      match
        Pia.build_source ~source_name:main_path ~contents:main_source
          ~options:snippet_options ()
      with
      | Error diagnostics ->
          check "piai v2 linking: separate build links" false;
          prerr_endline (Diagnostic.render_all diagnostics)
      | Ok artifact ->
          let log_path = artifact ^ ".test.log" in
          let status =
            Sys.command
              (Filename.quote artifact ^ " > " ^ Filename.quote log_path
             ^ " 2>&1")
          in
          let output =
            let channel = open_in_bin log_path in
            Fun.protect
              ~finally:(fun () -> close_in_noerr channel)
              (fun () ->
                really_input_string channel (in_channel_length channel))
          in
          check "piai v2 linking: separate build links" (status = 0);
          check_string "piai v2 linking: linked program output"
            "int:41\n42\n7\n" output;
          Sys.remove artifact)

let test_piai_generic_linking () =
  let directory = Filename.temp_file "pia-piai-gen" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let write_text path contents =
    let channel = open_out_bin path in
    Fun.protect
      ~finally:(fun () -> close_out_noerr channel)
      (fun () -> output_string channel contents)
  in
  let dep_path = Filename.concat directory "dep.pia" in
  let dep_source =
    {pia|
#[expose(identity, use_int)]

def identity[T](value: T) -> T:
    return value

def use_int() -> int:
    return identity(1)
|pia}
  in
  write_text dep_path dep_source;
  let object_options =
    { snippet_options with Pia__Check_session.emit_object = true }
  in
  match
    Pia.build_source ~source_name:dep_path ~contents:dep_source
      ~options:object_options ()
  with
  | Error diagnostics ->
      check "piai generic linking: object build" false;
      prerr_endline (Diagnostic.render_all diagnostics)
  | Ok _artifact -> (
      write_text
        (Filename.concat directory "dep.piai")
        (match
           Pia.contract_source ~source_name:dep_path ~contents:dep_source
             ~options:snippet_options ()
         with
        | Ok rendered -> rendered
        | Error _ -> "");
      Sys.remove dep_path;
      let main_path = Filename.concat directory "main.pia" in
      let main_source =
        {pia|
#[expose(main)]
from std_io import print
from dep import identity

def apply[T](value: T) -> T:
    return identity(value)

def main() -> unit:
    print(identity("hello"))
    print(identity([1, 2]))
    print(identity((1, "a")))
    print(apply("nested"))
    let f = identity
    print(f(42))
|pia}
      in
      write_text main_path main_source;
      match
        Pia.build_source ~source_name:main_path ~contents:main_source
          ~options:snippet_options ()
      with
      | Error diagnostics ->
          check "piai generic linking: new instantiations link" false;
          prerr_endline (Diagnostic.render_all diagnostics)
      | Ok artifact ->
          let log_path = artifact ^ ".test.log" in
          let status =
            Sys.command
              (Filename.quote artifact ^ " > " ^ Filename.quote log_path
             ^ " 2>&1")
          in
          let output =
            let channel = open_in_bin log_path in
            Fun.protect
              ~finally:(fun () -> close_in_noerr channel)
              (fun () ->
                really_input_string channel (in_channel_length channel))
          in
          check "piai generic linking: new instantiations link" (status = 0);
          check_string "piai generic linking: linked program output"
            "hello\n[1, 2]\n(1, a)\nnested\n42\n" output;
          Sys.remove artifact)

let test_piai_lifetime_linking () =
  let directory = Filename.temp_file "pia-piai-lt" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let write_text path contents =
    let channel = open_out_bin path in
    Fun.protect
      ~finally:(fun () -> close_out_noerr channel)
      (fun () -> output_string channel contents)
  in
  let dep_path = Filename.concat directory "dep.pia" in
  let dep_source =
    {pia|
#[expose(Box, Render)]

record Box['a, T]:
    value: T

trait Render:
    def render(value: Self) -> str

impl['a: 'b, 'b, T: Show] Render for Box['a, T]:
    def render(value: Self) -> str:
        return "dep-lt"
|pia}
  in
  write_text dep_path dep_source;
  let object_options =
    { snippet_options with Pia__Check_session.emit_object = true }
  in
  match
    Pia.build_source ~source_name:dep_path ~contents:dep_source
      ~options:object_options ()
  with
  | Error diagnostics ->
      check "piai lifetime linking: object build" false;
      prerr_endline (Diagnostic.render_all diagnostics)
  | Ok _artifact -> (
      write_text
        (Filename.concat directory "dep.piai")
        (match
           Pia.contract_source ~source_name:dep_path ~contents:dep_source
             ~options:snippet_options ()
         with
        | Ok rendered -> rendered
        | Error _ -> "");
      Sys.remove dep_path;
      let main_path = Filename.concat directory "main.pia" in
      let main_source =
        {pia|
#[expose(main)]
from std_io import print
from dep import Box, Render

def main() -> unit:
    print(render(Box(value=1)))
|pia}
      in
      write_text main_path main_source;
      match
        Pia.build_source ~source_name:main_path ~contents:main_source
          ~options:snippet_options ()
      with
      | Error diagnostics ->
          check "piai lifetime linking: build against contract only" false;
          prerr_endline (Diagnostic.render_all diagnostics)
      | Ok artifact ->
          let log_path = artifact ^ ".test.log" in
          let status =
            Sys.command
              (Filename.quote artifact ^ " > " ^ Filename.quote log_path
             ^ " 2>&1")
          in
          let output =
            let channel = open_in_bin log_path in
            Fun.protect
              ~finally:(fun () -> close_in_noerr channel)
              (fun () ->
                really_input_string channel (in_channel_length channel))
          in
          check "piai lifetime linking: build against contract only" (status = 0);
          check_string "piai lifetime linking: linked program output" "dep-lt\n"
            output;
          Sys.remove artifact)

let test_source_map () =
  let directory = Filename.temp_file "pia-smap" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let main_path = Filename.concat directory "main.pia" in
  let main_source =
    "from std_io import print\n\n\
     def main() -> unit:\n\
    \    let mut total = 20\n\
    \    total = total + 22\n\
    \    print(total)\n\
    \    return\n"
  in
  let channel = open_out_bin main_path in
  Fun.protect
    ~finally:(fun () -> close_out_noerr channel)
    (fun () -> output_string channel main_source);
  match
    Pia.build_source ~source_name:main_path ~contents:main_source
      ~options:snippet_options ()
  with
  | Error diagnostics ->
      check "source map: build" false;
      prerr_endline (Diagnostic.render_all diagnostics)
  | Ok artifact ->
      let map_path = artifact ^ ".c.map.json" in
      check "source map: sidecar written" (Sys.file_exists map_path);
      let read_all path =
        let channel = open_in_bin path in
        Fun.protect
          ~finally:(fun () -> close_in_noerr channel)
          (fun () -> really_input_string channel (in_channel_length channel))
      in
      let c_lines = String.split_on_char '\n' (read_all (artifact ^ ".c")) in
      let entries =
        match Pia.Json.parse (read_all map_path) with
        | Pia.Json.Obj fields -> (
            match List.assoc_opt "entries" fields with
            | Some (Pia.Json.Arr entries) -> entries
            | _ -> [])
        | _ -> []
      in
      let entry_line entry =
        match entry with
        | Pia.Json.Obj fields -> (
            match List.assoc_opt "generated_line" fields with
            | Some (Pia.Json.Int line) -> line
            | _ -> -1)
        | _ -> -1
      in
      let entry_source_line entry =
        match entry with
        | Pia.Json.Obj fields -> (
            match List.assoc_opt "line" fields with
            | Some (Pia.Json.Int line) -> line
            | _ -> -1)
        | _ -> -1
      in
      let generated_lines = List.map entry_line entries in
      let sorted =
        List.sort_uniq (fun left right -> compare left right) generated_lines
      in
      check "source map: entries sorted by generated line (values)"
        (generated_lines = sorted && generated_lines <> []);
      let line_at generated =
        if generated >= 1 && generated <= List.length c_lines then
          List.nth c_lines (generated - 1)
        else ""
      in
      let has_entry source_line needle =
        List.exists
          (fun entry ->
            entry_source_line entry = source_line
            && String.length (line_at (entry_line entry)) > 0
            && string_contains (line_at (entry_line entry)) needle)
          entries
      in
      check "source map: let statement maps to its initializer"
        (has_entry 4 "pia_int(20LL)");
      check "source map: return statement maps to return"
        (has_entry 7 "return pia_unit")

let test_pia_lockfile () =
  let directory = Filename.temp_file "pia-lockfile" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let write_text path contents =
    let channel = open_out_bin path in
    Fun.protect
      ~finally:(fun () -> close_out_noerr channel)
      (fun () -> output_string channel contents)
  in
  let read_text path =
    let channel = open_in_bin path in
    Fun.protect
      ~finally:(fun () -> close_in_noerr channel)
      (fun () -> really_input_string channel (in_channel_length channel))
  in
  let dep_dir = Filename.concat directory "deps/dep" in
  Sys.mkdir (Filename.concat directory "deps") 0o700;
  Sys.mkdir dep_dir 0o700;
  let dep_path = Filename.concat dep_dir "dep.pia" in
  let dep_source =
    "#[expose(read_port)]\n\
     from std_fs import read_file, fs_error_text\n\n\
     #[cap(fs)]\n\
     #[effect(fs)]\n\
     def read_port(path: str) -> str:\n\
    \    match read_file(path):\n\
    \        case Ok(contents):\n\
    \            return contents\n\
    \        case Err(_):\n\
    \            return \"\"\n"
  in
  write_text dep_path dep_source;
  let toml_path = Filename.concat directory "pia.toml" in
  let toml_with_grant =
    "[package]\n\
     name = \"demo\"\n\
     version = \"0.1.0\"\n\n\
     [dependencies]\n\
     dep = { path = \"deps/dep\" }\n\n\
     [permissions.dep]\n\
     fs.read = [\"data/**\"]\n"
  in
  let toml_without_grant =
    "[package]\n\
     name = \"demo\"\n\
     version = \"0.1.0\"\n\n\
     [dependencies]\n\
     dep = { path = \"deps/dep\" }\n"
  in
  write_text toml_path toml_with_grant;
  let main_path = Filename.concat directory "main.pia" in
  let main_source =
    "#[expose(main)]\n\
     from dep import read_port\n\n\
     def main() -> unit:\n\
    \    let _ = read_port(\"data/x.txt\")\n"
  in
  write_text main_path main_source;
  let has_code code =
    List.exists (fun diagnostic -> diagnostic.Diagnostic.code = code)
  in
  match Pia.Project.load_project_at directory with
  | Error diagnostics ->
      check "lockfile: project loads" false;
      prerr_endline (Diagnostic.render_all diagnostics)
  | Ok project -> (
      check "lockfile: project loads" true;
      (match Pia.Project.write_lock project with
      | Error diagnostics ->
          check "lockfile: lock writes" false;
          prerr_endline (Diagnostic.render_all diagnostics)
      | Ok () ->
          let lock_contents = read_text project.Pia.Project.lock_path in
          check "lockfile: lock contains dep checksum"
            (string_contains lock_contents "\"name\":\"dep\""
            && string_contains lock_contents "\"checksum\":\"sha256:"));
      (match
         Pia.check_source ~source_name:main_path ~contents:main_source
           ~options:snippet_options ()
       with
      | Ok () -> check "lockfile: check passes with grant" true
      | Error diagnostics ->
          check "lockfile: check passes with grant" false;
          prerr_endline (Diagnostic.render_all diagnostics));
      write_text dep_path (dep_source ^ "\n");
      (match
         Pia.check_source ~source_name:main_path ~contents:main_source
           ~options:snippet_options ()
       with
      | Ok () -> check "lockfile: tampered dep rejected" false
      | Error diagnostics ->
          check "lockfile: tampered dep rejected"
            (has_code "E_LOCK" diagnostics));
      write_text dep_path dep_source;
      write_text toml_path toml_without_grant;
      (match
         Pia.check_source ~source_name:main_path ~contents:main_source
           ~options:snippet_options ()
       with
      | Ok () -> check "lockfile: ungranted cap rejected" false
      | Error diagnostics ->
          check "lockfile: ungranted cap rejected"
            (has_code "E_LOCK_CAP_NOT_GRANTED" diagnostics));
      write_text toml_path toml_with_grant;
      match Pia.Project.verify_project project with
      | Ok () -> check "lockfile: verify passes after restore" true
      | Error diagnostics ->
          check "lockfile: verify passes after restore" false;
          prerr_endline (Diagnostic.render_all diagnostics))

let test_build_cache () =
  let project_root =
    match Sys.getenv_opt "DUNE_SOURCEROOT" with
    | Some root -> root
    | None -> Sys.getcwd ()
  in
  let executable = Filename.concat project_root "_build/default/bin/main.exe" in
  let directory = Filename.temp_file "pia-cache" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let write_text path contents =
    let channel = open_out_bin path in
    Fun.protect
      ~finally:(fun () -> close_out_noerr channel)
      (fun () -> output_string channel contents)
  in
  let read_text path =
    if not (Sys.file_exists path) then ""
    else
      let channel = open_in_bin path in
      Fun.protect
        ~finally:(fun () -> close_in_noerr channel)
        (fun () -> really_input_string channel (in_channel_length channel))
  in
  let helper_path = Filename.concat directory "helper.pia" in
  let main_path = Filename.concat directory "main.pia" in
  let greeting_source greeting =
    "#[expose(greeting)]\n\ndef greeting() -> str:\n    return \"" ^ greeting
    ^ "\"\n"
  in
  write_text helper_path (greeting_source "hello-cache");
  write_text main_path
    "from std_io import print\n\
     from helper import greeting\n\n\
     def main() -> unit:\n\
    \    print(greeting())\n";
  let cache_dir = Filename.concat directory "cache" in
  let cc_log = Filename.concat directory "cc.log" in
  let fake_cc = Filename.concat directory "fakecc.sh" in
  write_text fake_cc ("#!/bin/sh\necho cc >> " ^ cc_log ^ "\nexec cc \"$@\"\n");
  ignore (Sys.command ("chmod 755 " ^ Filename.quote fake_cc));
  let cc_invocations () =
    let contents = read_text cc_log in
    let rec count index total =
      if index >= String.length contents then total
      else count (index + 1) (total + if contents.[index] = '\n' then 1 else 0)
    in
    count 0 0
  in
  let output_path = Filename.concat directory "out.txt" in
  let artifact_path = Filename.concat directory "main.exe" in
  let generated_c = artifact_path ^ ".c" in
  let run_build extra_args =
    Sys.command
      (Printf.sprintf "CC=%s %s build --cache-dir %s %s %s > %s 2>&1"
         (Filename.quote fake_cc)
         (Filename.quote executable)
         (Filename.quote cache_dir) extra_args (Filename.quote main_path)
         (Filename.quote output_path))
  in
  let run_artifact () =
    ignore
      (Sys.command
         (Filename.quote artifact_path
         ^ " > " ^ Filename.quote output_path ^ " 2>&1"));
    read_text output_path
  in
  let first_status = run_build "" in
  let after_first = cc_invocations () in
  check "pia build populates the cache and invokes cc once"
    (first_status = 0 && after_first >= 1 && Sys.file_exists artifact_path);
  (try Sys.remove artifact_path with Sys_error _ -> ());
  (try Sys.remove generated_c with Sys_error _ -> ());
  (try Sys.remove (generated_c ^ ".map.json") with Sys_error _ -> ());
  let second_status = run_build "" in
  check "pia build restores a cache hit without invoking cc"
    (second_status = 0
    && cc_invocations () = after_first
    && Sys.file_exists artifact_path
    && Sys.file_exists generated_c
    && string_contains (run_artifact ()) "hello-cache");
  write_text helper_path (greeting_source "changed-cache");
  let third_status = run_build "" in
  check "pia build recompiles when a module hash changes"
    (third_status = 0
    && cc_invocations () > after_first
    && string_contains (run_artifact ()) "changed-cache");
  let info_status =
    Sys.command
      (Printf.sprintf "%s cache info --cache-dir %s > %s 2>&1"
         (Filename.quote executable)
         (Filename.quote cache_dir)
         (Filename.quote output_path))
  in
  let info_before = read_text output_path in
  check "pia cache info reports stored entries"
    (info_status = 0 && string_contains info_before "entries: 2");
  let clear_status =
    Sys.command
      (Printf.sprintf "%s cache clear --cache-dir %s > %s 2>&1"
         (Filename.quote executable)
         (Filename.quote cache_dir)
         (Filename.quote output_path))
  in
  check "pia cache clear removes entries"
    (clear_status = 0
    && string_contains (read_text output_path) "cache cleared: 2");
  let before_no_cache = cc_invocations () in
  (try Sys.remove artifact_path with Sys_error _ -> ());
  let no_cache_status = run_build "--no-cache" in
  check "pia build --no-cache always invokes cc"
    (no_cache_status = 0 && cc_invocations () > before_no_cache);
  (try Sys.remove helper_path with Sys_error _ -> ());
  (try Sys.remove main_path with Sys_error _ -> ());
  (try Sys.remove fake_cc with Sys_error _ -> ());
  (try Sys.remove cc_log with Sys_error _ -> ());
  (try Sys.remove output_path with Sys_error _ -> ());
  (try Sys.remove artifact_path with Sys_error _ -> ());
  (try Sys.remove generated_c with Sys_error _ -> ());
  (try Sys.remove (generated_c ^ ".map.json") with Sys_error _ -> ());
  (try Sys.rmdir cache_dir with Sys_error _ -> ());
  try Sys.rmdir directory with Sys_error _ -> ()

let test_user_c_link () =
  let project_root =
    match Sys.getenv_opt "DUNE_SOURCEROOT" with
    | Some root -> root
    | None -> Sys.getcwd ()
  in
  let executable = Filename.concat project_root "_build/default/bin/main.exe" in
  let directory = Filename.temp_file "pia-cfile" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let write_text path contents =
    let channel = open_out_bin path in
    Fun.protect
      ~finally:(fun () -> close_out_noerr channel)
      (fun () -> output_string channel contents)
  in
  let read_text path =
    if not (Sys.file_exists path) then ""
    else
      let channel = open_in_bin path in
      Fun.protect
        ~finally:(fun () -> close_in_noerr channel)
        (fun () -> really_input_string channel (in_channel_length channel))
  in
  let main_path = Filename.concat directory "main.pia" in
  let c_path = Filename.concat directory "extra.c" in
  let log_path = Filename.concat directory "build.log" in
  write_text main_path
    {pia|#[privileges(ffi.native, stdio.print)]
#[expose(main)]
#[cap(stdio, unsafe)]
#[effect(stdio, unsafe)]

from std_io import print

module UnsafeFFI:
    #[expose(triple_len)]
    #[privileges(ffi.native)]
    #[extern(pia_triple)]
    extern def c_triple(values: list[int]) -> int

    def triple_len(values: list[int]) -> int:
        with unsafe: Unsafe:
            let count = c_triple(values)
            return count

def main() -> unit:
    print(UnsafeFFI.triple_len([1, 2, 3]))
|pia};
  write_text c_path
    "#include \"pia_runtime.h\"\n\n\
     PValue pia_triple(PValue values) {\n\
    \    PValue n = pia_len_value(values);\n\
    \    return pia_int(3 * n.int_value);\n\
     }\n";
  let status =
    Sys.command
      (Printf.sprintf "timeout 120 %s build --no-cache --c-file %s %s > %s 2>&1"
         (Filename.quote executable)
         (Filename.quote c_path) (Filename.quote main_path)
         (Filename.quote log_path))
  in
  check "pia build --c-file links user C" (status = 0);
  if status <> 0 then prerr_endline (read_text log_path);
  let artifact = Filename.concat directory "main.exe" in
  let run_log = Filename.concat directory "run.log" in
  let run_status =
    if status = 0 then
      Sys.command
        (Printf.sprintf "timeout 60 %s > %s 2>&1" (Filename.quote artifact)
           (Filename.quote run_log))
    else -1
  in
  check_string "pia build --c-file program output" "9\n" (read_text run_log);
  check "pia build --c-file program runs" (run_status = 0);
  let missing_status =
    Sys.command
      (Printf.sprintf "timeout 120 %s build --no-cache --c-file %s %s > %s 2>&1"
         (Filename.quote executable)
         (Filename.quote (Filename.concat directory "missing.c"))
         (Filename.quote main_path) (Filename.quote log_path))
  in
  check "pia build --c-file missing file rejected"
    (missing_status <> 0
    && string_contains (read_text log_path) "not found (--c-file)");
  let object_status =
    Sys.command
      (Printf.sprintf "timeout 120 %s build --object --c-file %s %s > %s 2>&1"
         (Filename.quote executable)
         (Filename.quote c_path) (Filename.quote main_path)
         (Filename.quote log_path))
  in
  check "pia build --object --c-file rejected"
    (object_status <> 0
    && string_contains (read_text log_path)
         "cannot combine --object with --c-file");
  List.iter
    (fun path -> try Sys.remove path with Sys_error _ -> ())
    [
      main_path;
      c_path;
      log_path;
      run_log;
      artifact;
      artifact ^ ".c";
      artifact ^ ".c.map.json";
      artifact ^ ".build.log";
    ];
  try Sys.rmdir directory with Sys_error _ -> ()

let test_pia_pion_program () =
  (* The standalone package manager prototype is written in Pia
     itself (tools/pion/main.pia): build it with pia, then drive
     init/add/verify/install/remove and a real dependency run. *)
  let project_root =
    match Sys.getenv_opt "DUNE_SOURCEROOT" with
    | Some root -> root
    | None -> Sys.getcwd ()
  in
  let executable = Filename.concat project_root "_build/default/bin/main.exe" in
  let directory = Filename.temp_file "pia-pia-pion" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let write_text path contents =
    let channel = open_out_bin path in
    Fun.protect
      ~finally:(fun () -> close_out_noerr channel)
      (fun () -> output_string channel contents)
  in
  let read_text path =
    if not (Sys.file_exists path) then ""
    else
      let channel = open_in_bin path in
      Fun.protect
        ~finally:(fun () -> close_in_noerr channel)
        (fun () -> really_input_string channel (in_channel_length channel))
  in
  let run_in dir commandline log_name =
    let log_path = Filename.concat directory log_name in
    let status =
      Sys.command
        (Printf.sprintf "cd %s && timeout 300 %s > %s 2>&1" (Filename.quote dir)
           commandline (Filename.quote log_path))
    in
    (status, read_text log_path)
  in
  let pion_src = Filename.concat project_root "tools/pion/main.pia" in
  let pion_copy = Filename.concat directory "main.pia" in
  write_text pion_copy (read_text pion_src);
  let build_status, build_log =
    run_in directory
      (Printf.sprintf "%s build --no-cache %s"
         (Filename.quote executable)
         (Filename.quote pion_copy))
      "pion-build.log"
  in
  check "pia-written pion builds with pia" (build_status = 0);
  if build_status <> 0 then prerr_endline build_log;
  let pion_bin = Filename.concat directory "main.exe" in
  let dep_dir = Filename.concat directory "dep" in
  Sys.mkdir dep_dir 0o700;
  write_text
    (Filename.concat dep_dir "pia.toml")
    "[package]\nname = \"piondep\"\nversion = \"0.2.0\"\n";
  write_text
    (Filename.concat dep_dir "piondep.pia")
    "#[expose(answer)]\n\ndef answer() -> int:\n    return 42\n";
  let app_dir = Filename.concat directory "app" in
  let init_status, _ =
    run_in directory
      (Printf.sprintf "%s init app" (Filename.quote pion_bin))
      "pion-init.log"
  in
  check "pia-written pion init"
    (init_status = 0
    && string_contains
         (read_text (Filename.concat app_dir "pia.toml"))
         "strict = true");
  let add_status, _ =
    run_in app_dir
      (Printf.sprintf "%s add piondep ../dep" (Filename.quote pion_bin))
      "pion-add.log"
  in
  check "pia-written pion add writes manifest and lock"
    (add_status = 0
    && string_contains
         (read_text (Filename.concat app_dir "pia.toml"))
         "piondep = { path = \"../dep\" }"
    && string_contains
         (read_text (Filename.concat app_dir "pia.lock"))
         "\"kind\":\"path\"");
  let verify_status, verify_log =
    run_in app_dir (Filename.quote pion_bin ^ " verify") "pion-verify.log"
  in
  check "pia-written pion verify accepts lock"
    (verify_status = 0 && string_contains verify_log "lock ok: 1 dependencies");
  let install_status, _ =
    run_in app_dir (Filename.quote pion_bin ^ " install") "pion-install.log"
  in
  check "pia-written pion install materializes vendor"
    (install_status = 0
    && Sys.file_exists
         (Filename.concat app_dir ".pion/vendor/piondep/piondep.pia"));
  write_text
    (Filename.concat app_dir "main.pia")
    "#[expose(main)]\n\
     #[privileges(stdio.print)]\n\
     #[cap(stdio)]\n\
     #[effect(stdio)]\n\n\
     from std_io import print\n\
     from piondep import answer\n\n\
     def main() -> unit:\n\
    \    print(answer())\n";
  let run_status, run_log =
    run_in app_dir
      (Printf.sprintf "%s run --no-cache %s"
         (Filename.quote executable)
         (Filename.quote (Filename.concat app_dir "main.pia")))
      "app-run.log"
  in
  check "pia-written pion dependency resolves at run"
    (run_status = 0 && string_contains run_log "42");
  let remove_status, _ =
    run_in app_dir
      (Printf.sprintf "%s remove piondep" (Filename.quote pion_bin))
      "pion-remove.log"
  in
  check "pia-written pion remove deletes entry"
    (remove_status = 0
    && not
         (string_contains
            (read_text (Filename.concat app_dir "pia.toml"))
            "piondep ="));
  ignore (Sys.command ("rm -rf " ^ Filename.quote directory))

let test_privileges () =
  check_ok "privileges: nested module ceiling with narrowed function"
    {pia|#[expose(main)]

from std_io import print

module FileSystem:
    #[expose(read_config, update_config)]
    #[privileges(
        filesystem.read,
        filesystem.write(max_bytes=1048576)
    )]
    from std_fs import read_file, write_file, FsError

    def read_config(path: str) -> result[str, FsError]:
        return read_file(path)

    #[privileges(
        filesystem.read,
        filesystem.write(max_bytes=4096)
    )]
    def update_config(path: str, content: str) -> result[unit, FsError]:
        return write_file(path, content)

def main() -> unit:
    match FileSystem.update_config("x.txt", "host=example"):
        case Err(_error):
            print("write failed")
        case Ok(_):
            match FileSystem.read_config("x.txt"):
                case Ok(content):
                    print(content)
                case Err(_error):
                    print("read failed")
|pia};
  check_ok "privileges: file-level ceiling and narrower function"
    "#[expose(main)]\n\
     #[privileges(filesystem.write(max_bytes=1048576))]\n\n\
     from std_fs import write_file, FsError\n\n\
     #[privileges(filesystem.write(max_bytes=4096))]\n\
     def update_config(path: str, content: str) -> result[unit, FsError]:\n\
    \    return write_file(path, content)\n\n\
     def main() -> unit:\n\
    \    let _ = update_config(\"x.txt\", \"y\")";
  check_ok "privileges: with fs grants inside empty declaration"
    "#[expose(main)]\n\n\
     from std_fs import write_file, FsError\n\n\
     #[privileges()]\n\
     def main() -> unit:\n\
    \    with fs: Fs:\n\
    \        match write_file(\"x.txt\", \"y\"):\n\
    \            case Ok(_):\n\
    \                unit\n\
    \            case Err(_):\n\
    \                unit";
  check_ok "privileges: domain wildcard"
    "#[expose(main)]\n\n\
     #[privileges(filesystem.*)]\n\
     def main() -> unit:\n\
    \    unit";
  expect_error "privileges: unknown privilege" "E_PRIVILEGE_UNKNOWN"
    "#[expose(main)]\n\
     #[privileges(filesystem.nope)]\n\
     def main() -> unit:\n\
    \    unit";
  expect_error "privileges: duplicate privilege" "E_PRIVILEGE_DUPLICATE"
    "#[expose(main)]\n\
     #[privileges(filesystem.read, filesystem.read)]\n\
     def main() -> unit:\n\
    \    unit";
  expect_error "privileges: unknown parameter" "E_PRIVILEGE_PARAM"
    "#[expose(main)]\n\
     #[privileges(filesystem.write(maxbytes=1))]\n\
     def main() -> unit:\n\
    \    unit";
  expect_error "privileges: non-positive bound" "E_PRIVILEGE_VALUE"
    "#[expose(main)]\n\
     #[privileges(filesystem.write(max_bytes=0))]\n\
     def main() -> unit:\n\
    \    unit";
  expect_error "privileges: function exceeds module ceiling"
    "E_PRIVILEGE_OUTSIDE_MODULE"
    "#[expose(main)]\n\
     #[privileges(filesystem.write(max_bytes=1048576))]\n\n\
     from std_fs import write_file, FsError\n\n\
     #[privileges(filesystem.write(max_bytes=2097152))]\n\
     def update_config(path: str, content: str) -> result[unit, FsError]:\n\
    \    return write_file(path, content)\n\n\
     def main() -> unit:\n\
    \    let _ = update_config(\"x.txt\", \"y\")";
  expect_error "privileges: nested module exceeds library ceiling"
    "E_PRIVILEGE_OUTSIDE_MODULE"
    {pia|#[expose(main, base)]
#[privileges(filesystem.write(max_bytes=100))]

def base() -> int:
    return 0

module Inner:
    #[expose(wider)]
    #[privileges(filesystem.write(max_bytes=200))]
    def wider() -> int:
        return base() + 1

def main() -> unit:
    let _ = Inner.wider()
    unit
|pia};
  expect_error "privileges: undeclared operation" "E_PRIVILEGE_MISSING_CALLER"
    "#[expose(main)]\n\n\
     from std_fs import write_file, FsError\n\n\
     #[privileges(filesystem.read)]\n\
     def update_config(path: str, content: str) -> result[unit, FsError]:\n\
    \    return write_file(path, content)\n\n\
     def main() -> unit:\n\
    \    let _ = update_config(\"x.txt\", \"y\")";
  expect_error "privileges: caller bound narrower than callee"
    "E_PRIVILEGE_MISSING_CALLER"
    "#[expose(main)]\n\n\
     from std_fs import write_file, FsError\n\n\
     #[privileges(filesystem.write(max_bytes=4096))]\n\
     def update_config(path: str, content: str) -> result[unit, FsError]:\n\
    \    return write_file(path, content)\n\n\
     #[privileges(filesystem.write(max_bytes=1024))]\n\
     def caller(path: str, content: str) -> result[unit, FsError]:\n\
    \    return update_config(path, content)\n\n\
     def main() -> unit:\n\
    \    let _ = caller(\"x.txt\", \"y\")";
  expect_error "privileges: literal exceeds max_bytes" "E_PRIVILEGE_LIMIT"
    "#[expose(main)]\n\n\
     from std_fs import write_file, FsError\n\n\
     #[privileges(filesystem.write(max_bytes=4))]\n\
     def update_config(path: str) -> result[unit, FsError]:\n\
    \    return write_file(path, \"12345\")\n\n\
     def main() -> unit:\n\
    \    let _ = update_config(\"x.txt\")";
  expect_error "privileges: literal env name outside names" "E_PRIVILEGE_LIMIT"
    "#[expose(main)]\n\n\
     from std_env import get_env\n\n\
     #[privileges(env.read(names=[\"HOME\"]))]\n\
     def home() -> option[str]:\n\
    \    return get_env(\"PATH\")\n\n\
     def main() -> unit:\n\
    \    let _ = home()";
  expect_error "privileges: contradicts declared cap" "E_PRIVILEGE_CONFLICT"
    "#[expose(main)]\n\
     #[cap(stdio)]\n\
     #[privileges(filesystem.read)]\n\
     def main() -> unit:\n\
    \    unit";
  expect_error "privileges: contradicts pure effect" "E_PRIVILEGE_CONFLICT"
    "#[expose(main)]\n\
     #[effect(pure)]\n\
     #[privileges(stdio.print)]\n\
     def main() -> unit:\n\
    \    unit";
  (* Contract rendering + consumable boundary *)
  let directory = Filename.temp_file "pia-privileges" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let write_text path contents =
    let channel = open_out_bin path in
    Fun.protect
      ~finally:(fun () -> close_out_noerr channel)
      (fun () -> output_string channel contents)
  in
  let dep_path = Filename.concat directory "dep.pia" in
  let dep_source =
    {pia|#[expose(update_config)]
#[privileges(filesystem.write(max_bytes=1048576))]

from std_fs import write_file, FsError

#[privileges(filesystem.write(max_bytes=4096))]
def update_config(path: str, content: str) -> result[unit, FsError]:
    return write_file(path, content)
|pia}
  in
  write_text dep_path dep_source;
  (match
     Pia.contract_source ~source_name:dep_path ~contents:dep_source
       ~options:snippet_options ()
   with
  | Error diagnostics ->
      check "privileges: contract generation" false;
      prerr_endline (Diagnostic.render_all diagnostics)
  | Ok rendered ->
      check "privileges: contract carries module ceiling"
        (string_contains rendered
           "\"module_privileges\":[{\"name\":\"filesystem.write\"");
      check "privileges: contract carries caller privileges"
        (string_contains rendered "\"caller_required_privileges\"");
      write_text (Filename.concat directory "dep.piai") rendered);
  Sys.remove dep_path;
  let main_path = Filename.concat directory "main.pia" in
  let narrow_source =
    "#[expose(main)]\n\
     from dep import update_config\n\n\
     #[privileges(filesystem.write(max_bytes=1024))]\n\
     def main() -> unit:\n\
    \    let _ = update_config(\"x.txt\", \"y\")\n\
    \    unit\n"
  in
  write_text main_path narrow_source;
  (match
     Pia.check_source ~source_name:main_path ~contents:narrow_source
       ~options:snippet_options ()
   with
  | Ok () -> check "privileges: contract bound enforced on importer" false
  | Error diagnostics ->
      check "privileges: contract bound enforced on importer"
        (List.exists
           (fun diagnostic ->
             diagnostic.Diagnostic.code = "E_PRIVILEGE_MISSING_CALLER")
           diagnostics));
  let wide_source =
    "#[expose(main)]\n\
     from dep import update_config\n\n\
     #[privileges(filesystem.write(max_bytes=8192))]\n\
     def main() -> unit:\n\
    \    let _ = update_config(\"x.txt\", \"y\")\n\
    \    unit\n"
  in
  (match
     Pia.check_source ~source_name:main_path ~contents:wide_source
       ~options:snippet_options ()
   with
  | Ok () -> check "privileges: wider caller accepted through contract" true
  | Error diagnostics ->
      check "privileges: wider caller accepted through contract" false;
      prerr_endline (Diagnostic.render_all diagnostics));
  (* A privilege parameter with an unknown kind in a .piai contract
     must reject the contract, not be silently dropped (which would
     widen the privilege to unbounded). *)
  let replace_all needle replacement haystack =
    let needle_length = String.length needle in
    let rec loop index accumulated =
      if index + needle_length > String.length haystack then
        String.concat ""
          (List.rev
             (String.sub haystack index (String.length haystack - index)
             :: accumulated))
      else if String.sub haystack index needle_length = needle then
        loop (index + needle_length) (replacement :: accumulated)
      else loop (index + 1) (String.sub haystack index 1 :: accumulated)
    in
    loop 0 []
  in
  let dep_contract =
    let channel = open_in_bin (Filename.concat directory "dep.piai") in
    Fun.protect
      ~finally:(fun () -> close_in_noerr channel)
      (fun () -> really_input_string channel (in_channel_length channel))
  in
  let tampered =
    replace_all "\"name\":\"max_bytes\",\"value\":{\"kind\":\"int\""
      "\"name\":\"max_bytes\",\"value\":{\"kind\":\"bogus\"" dep_contract
  in
  write_text (Filename.concat directory "dep.piai") tampered;
  (match
     Pia.check_source ~source_name:main_path ~contents:wide_source
       ~options:snippet_options ()
   with
  | Ok () -> check "privileges: malformed contract privilege rejected" false
  | Error diagnostics ->
      check "privileges: malformed contract privilege rejected"
        (List.exists
           (fun diagnostic ->
             diagnostic.Diagnostic.code = "E_CONTRACT"
             && string_contains diagnostic.Diagnostic.message
                  "malformed privilege")
           diagnostics));
  (* Library grants in pia.toml *)
  let project_dir = Filename.concat directory "proj" in
  Sys.mkdir project_dir 0o700;
  Sys.mkdir (Filename.concat project_dir "deps") 0o700;
  let dep_dir = Filename.concat project_dir "deps/dep" in
  Sys.mkdir dep_dir 0o700;
  write_text (Filename.concat dep_dir "dep.pia") dep_source;
  let toml_path = Filename.concat project_dir "pia.toml" in
  let write_toml verb =
    write_text toml_path
      ("[package]\n\
        name = \"demo\"\n\
        version = \"0.1.0\"\n\n\
        [dependencies]\n\
        dep = { path = \"deps/dep\" }\n\n\
        [permissions.dep]\n" ^ verb ^ " = []\n")
  in
  write_toml "filesystem.write";
  match Pia.Project.load_project_at project_dir with
  | Error diagnostics ->
      check "privileges: project loads for grants" false;
      prerr_endline (Diagnostic.render_all diagnostics)
  | Ok project -> (
      (match Pia.Project.write_lock project with
      | Ok () -> check "privileges: lock writes for grants" true
      | Error diagnostics ->
          check "privileges: lock writes for grants" false;
          prerr_endline (Diagnostic.render_all diagnostics));
      let grant_main = Filename.concat project_dir "main.pia" in
      let grant_source =
        "#[expose(main)]\n\
         from dep import update_config\n\n\
         def main() -> unit:\n\
        \    let _ = update_config(\"x.txt\", \"y\")\n\
        \    unit\n"
      in
      (match
         Pia.check_source ~source_name:grant_main ~contents:grant_source
           ~options:snippet_options ()
       with
      | Ok () -> check "privileges: library grant file-level covers dep" true
      | Error diagnostics ->
          check "privileges: library grant file-level covers dep" false;
          prerr_endline (Diagnostic.render_all diagnostics));
      write_toml "\"filesystem.write(max_bytes=1024)\"";
      match
        Pia.check_source ~source_name:grant_main ~contents:grant_source
          ~options:snippet_options ()
      with
      | Ok () ->
          check "privileges: bounded library grant rejects wider dep" false
      | Error diagnostics ->
          check "privileges: bounded library grant rejects wider dep"
            (List.exists
               (fun diagnostic ->
                 diagnostic.Diagnostic.code = "E_PRIVILEGE_NOT_GRANTED")
               diagnostics))

let test_strict_and_transitive_lock () =
  let strict_options = { snippet_options with strict = true } in
  let has_code code diagnostics =
    List.exists (fun d -> d.Diagnostic.code = code) diagnostics
  in
  let check_strict name source =
    match
      Pia.check_source ~source_name:"test.pia" ~contents:source
        ~options:strict_options ()
    with
    | Ok () -> check name true
    | Error diagnostics ->
        check name false;
        prerr_endline (Diagnostic.render_all diagnostics)
  in
  let expect_strict_error name code source =
    match
      Pia.check_source ~source_name:"test.pia" ~contents:source
        ~options:strict_options ()
    with
    | Ok () -> check name false
    | Error diagnostics -> check name (has_code code diagnostics)
  in
  expect_strict_error "strict: undeclared exposed main rejected"
    "E_STRICT_UNDECLARED"
    "#[expose(main)]\n\
     from std_io import print\n\n\
     def main() -> unit:\n\
    \    print(\"hi\")\n";
  check_strict "strict: declared exposed main accepted"
    "#[expose(main)]\n\
     #[cap(stdio)]\n\
     #[effect(stdio)]\n\
     #[privileges(stdio.print)]\n\
     from std_io import print\n\n\
     def main() -> unit:\n\
    \    print(\"hi\")\n";
  check_strict "strict: pure exposed function needs no declaration"
    "#[expose(inc)]\n\ndef inc(x: int) -> int:\n    return x + 1\n";
  (match
     Pia.check_source ~source_name:"test.pia"
       ~contents:
         "#[expose(main)]\n\
          from std_io import print\n\n\
          def main() -> unit:\n\
         \    print(\"hi\")\n"
       ~options:{ snippet_options with release = true }
       ()
   with
  | Ok () -> check "strict: --release implies strict" false
  | Error diagnostics ->
      check "strict: --release implies strict"
        (has_code "E_STRICT_UNDECLARED" diagnostics));
  (* Privilege path scopes *)
  check_ok "privileges: literal path in scope accepted"
    "#[expose(main)]\n\
     #[cap(fs, stdio)]\n\
     #[effect(fs, stdio)]\n\
     #[privileges(filesystem.read(paths=[\"data/**\"]), stdio.print)]\n\n\
     from std_fs import read_file, fs_error_text\n\
     from std_io import print\n\n\
     def main() -> unit:\n\
    \    match read_file(\"data/ok.txt\"):\n\
    \        case Ok(t):\n\
    \            print(t)\n\
    \        case Err(e):\n\
    \            print(fs_error_text(e))\n";
  expect_error "privileges: literal path out of scope rejected"
    "E_PRIVILEGE_LIMIT"
    "#[expose(main)]\n\
     #[cap(fs, stdio)]\n\
     #[effect(fs, stdio)]\n\
     #[privileges(filesystem.read(paths=[\"data/**\"]), stdio.print)]\n\n\
     from std_fs import read_file, fs_error_text\n\
     from std_io import print\n\n\
     def main() -> unit:\n\
    \    match read_file(\"secret/key.txt\"):\n\
    \        case Ok(t):\n\
    \            print(t)\n\
    \        case Err(e):\n\
    \            print(fs_error_text(e))\n";
  expect_error "privileges: invalid path scope rejected" "E_PRIVILEGE_VALUE"
    "#[expose(main)]\n\
     #[cap(fs)]\n\
     #[effect(fs)]\n\
     #[privileges(filesystem.read(paths=[\"../x\"]))]\n\n\
     from std_fs import read_file, fs_error_text\n\n\
     def main() -> unit:\n\
    \    match read_file(\"x\"):\n\
    \        case Ok(_t):\n\
    \            unit\n\
    \        case Err(_e):\n\
    \            unit\n";
  expect_error "privileges: path scope widening rejected"
    "E_PRIVILEGE_OUTSIDE_MODULE"
    "#[expose(main)]\n\
     #[cap(fs, stdio)]\n\
     #[effect(fs, stdio)]\n\
     #[privileges(filesystem.write(paths=[\"data/**\"]), stdio.print)]\n\n\
     from std_fs import write_file, FsError\n\
     from std_io import print\n\n\
     #[privileges(filesystem.write(paths=[\"data/out.txt\", \"other.txt\"]))]\n\
     def save(content: str) -> result[unit, FsError]:\n\
    \    return write_file(\"data/out.txt\", content)\n\n\
     def main() -> unit:\n\
    \    print(\"x\")\n";
  expect_error "privileges: literal path with .. escapes scope rejected"
    "E_PRIVILEGE_LIMIT"
    "#[expose(main)]\n\
     #[cap(fs, stdio)]\n\
     #[effect(fs, stdio)]\n\
     #[privileges(filesystem.read(paths=[\"data/**\"]), stdio.print)]\n\n\
     from std_fs import read_file, fs_error_text\n\
     from std_io import print\n\n\
     def main() -> unit:\n\
    \    match read_file(\"data/../secret.txt\"):\n\
    \        case Ok(t):\n\
    \            print(t)\n\
    \        case Err(e):\n\
    \            print(fs_error_text(e))\n";
  expect_error "privileges: absolute literal path escapes ** scope rejected"
    "E_PRIVILEGE_LIMIT"
    "#[expose(main)]\n\
     #[cap(fs, stdio)]\n\
     #[effect(fs, stdio)]\n\
     #[privileges(filesystem.read(paths=[\"**\"]), stdio.print)]\n\n\
     from std_fs import read_file, fs_error_text\n\
     from std_io import print\n\n\
     def main() -> unit:\n\
    \    match read_file(\"/etc/passwd\"):\n\
    \        case Ok(t):\n\
    \            print(t)\n\
    \        case Err(e):\n\
    \            print(fs_error_text(e))\n";
  expect_error "privileges: bound laundering through undeclared helper rejected"
    "E_PRIVILEGE_MISSING_CALLER"
    "#[expose(main)]\n\n\
     from std_fs import write_file, FsError\n\n\
     #[privileges(filesystem.write(max_bytes=4096))]\n\
     def inner(path: str, content: str) -> result[unit, FsError]:\n\
    \    return write_file(path, content)\n\n\
     def middle(path: str, content: str) -> result[unit, FsError]:\n\
    \    return inner(path, content)\n\n\
     #[privileges(filesystem.write(max_bytes=1024))]\n\
     def main() -> unit:\n\
    \    let _ = middle(\"x.txt\", \"y\")\n\
    \    unit\n";
  expect_error "privileges: crypto.verify is not crypto.sign"
    "E_PRIVILEGE_MISSING_CALLER"
    "#[expose(main)]\n\n\
     from std_crypto import ed25519_verify\n\n\
     #[privileges(crypto.sign)]\n\
     def main() -> unit:\n\
    \    let _ = ed25519_verify(\"k\", \"m\", \"s\")\n\
    \    unit\n";
  expect_error "privileges: removed filesystem.max_open_files is unknown"
    "E_PRIVILEGE_UNKNOWN"
    "#[expose(main)]\n\
     #[privileges(filesystem.max_open_files(10))]\n\n\
     def main() -> unit:\n\
    \    unit\n";
  (* Temp project: app -> mid -> leaf, plus an orphan-impl fixture. *)
  let directory = Filename.temp_file "pia-strict-proj" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let write_text path contents =
    let channel = open_out_bin path in
    Fun.protect
      ~finally:(fun () -> close_out_noerr channel)
      (fun () -> output_string channel contents)
  in
  let read_text path =
    let channel = open_in_bin path in
    Fun.protect
      ~finally:(fun () -> close_in_noerr channel)
      (fun () -> really_input_string channel (in_channel_length channel))
  in
  let mkdir_all parent name =
    Sys.mkdir (Filename.concat parent name) 0o700;
    Filename.concat parent name
  in
  let app_dir = mkdir_all directory "app" in
  let mid_dir = mkdir_all directory "mid" in
  let leaf_dir = mkdir_all directory "leaf" in
  let leaf_path = Filename.concat leaf_dir "leaf.pia" in
  let leaf_source =
    "#[expose(value)]\n\ndef value() -> int:\n    return 42\n"
  in
  write_text leaf_path leaf_source;
  write_text
    (Filename.concat leaf_dir "pia.toml")
    "[package]\nname = \"leaf\"\nversion = \"1.0.0\"\n";
  write_text
    (Filename.concat mid_dir "mid.pia")
    "#[expose(mid_value)]\n\n\
     from leaf import value\n\n\
     def mid_value() -> int:\n\
    \    return value() + 1\n";
  write_text
    (Filename.concat mid_dir "pia.toml")
    "[package]\n\
     name = \"mid\"\n\
     version = \"0.2.0\"\n\n\
     [dependencies]\n\
     leaf = { path = \"../leaf\" }\n";
  let app_main_path = Filename.concat app_dir "main.pia" in
  let app_main_source =
    "#[expose(main)]\n\
     from mid import mid_value\n\
     from std_io import print\n\n\
     def main() -> unit:\n\
    \    print(to_str(mid_value()))\n"
  in
  write_text app_main_path app_main_source;
  let app_toml strict =
    "[package]\n\
     name = \"app\"\n\
     version = \"0.1.0\"\n\n\
     [dependencies]\n\
     mid = { path = \"../mid\" }\n\n\
     [policy]\n\
     strict = "
    ^ (if strict then "true" else "false")
    ^ "\n"
  in
  write_text (Filename.concat app_dir "pia.toml") (app_toml false);
  (match Pia.Project.load_project_at app_dir with
  | Error diagnostics ->
      check "transitive lock: project loads" false;
      prerr_endline (Diagnostic.render_all diagnostics)
  | Ok project ->
      check "transitive lock: project loads" true;
      (match Pia.Project.write_lock project with
      | Error diagnostics ->
          check "transitive lock: lock writes" false;
          prerr_endline (Diagnostic.render_all diagnostics)
      | Ok () ->
          let lock_contents = read_text project.Pia.Project.lock_path in
          check "transitive lock: leaf pinned transitively"
            (string_contains lock_contents "\"name\":\"leaf\"");
          check "transitive lock: contract_sha256 recorded"
            (string_contains lock_contents "\"contract_sha256\":\"sha256:"));
      (match Pia.Project.verify_project project with
      | Ok () -> check "transitive lock: verify ok" true
      | Error diagnostics ->
          check "transitive lock: verify ok" false;
          prerr_endline (Diagnostic.render_all diagnostics));
      (match Pia.Project.install_project project with
      | Error diagnostics ->
          check "transitive lock: install vendors deps" false;
          prerr_endline (Diagnostic.render_all diagnostics)
      | Ok vendor_root ->
          check "transitive lock: install vendors deps"
            (Sys.file_exists (Filename.concat vendor_root "mid/mid.pia")
            && Sys.file_exists (Filename.concat vendor_root "leaf/leaf.pia")));
      (match
         Pia.check_source ~source_name:app_main_path ~contents:app_main_source
           ~options:snippet_options ()
       with
      | Ok () -> check "transitive lock: app->mid->leaf resolves" true
      | Error diagnostics ->
          check "transitive lock: app->mid->leaf resolves" false;
          prerr_endline (Diagnostic.render_all diagnostics));
      write_text (Filename.concat app_dir "pia.toml") (app_toml true);
      (match
         Pia.check_source ~source_name:app_main_path ~contents:app_main_source
           ~options:snippet_options ()
       with
      | Ok () -> check "strict: project policy strict rejected undeclared" false
      | Error diagnostics ->
          check "strict: project policy strict rejected undeclared"
            (has_code "E_STRICT_UNDECLARED" diagnostics));
      write_text (Filename.concat app_dir "pia.toml") (app_toml false);
      write_text leaf_path (leaf_source ^ "\n");
      (match
         Pia.check_source ~source_name:app_main_path ~contents:app_main_source
           ~options:snippet_options ()
       with
      | Ok () -> check "transitive lock: tampered leaf rejected" false
      | Error diagnostics ->
          check "transitive lock: tampered leaf rejected"
            (has_code "E_LOCK" diagnostics));
      write_text leaf_path leaf_source);
  (* Orphan impl fixture. *)
  let orphan_dir = mkdir_all directory "orphan" in
  write_text
    (Filename.concat orphan_dir "render.pia")
    "#[expose(Render)]\n\ntrait Render:\n    def render(value: Self) -> str\n";
  write_text
    (Filename.concat orphan_dir "point.pia")
    "#[expose(Point)]\n\nrecord Point:\n    x: int\n";
  let orphan_main_path = Filename.concat orphan_dir "main.pia" in
  let orphan_main =
    "#[expose(main)]\n\
     #[cap(stdio)]\n\
     #[effect(stdio)]\n\
     #[privileges(stdio.print)]\n\n\
     from render import Render\n\
     from point import Point\n\
     from std_io import print\n\n\
     impl Render for Point:\n\
    \    def render(value: Point) -> str:\n\
    \        return \"p\"\n\n\
     def main() -> unit:\n\
    \    print(render(Point(x=1)))\n"
  in
  write_text orphan_main_path orphan_main;
  (match
     Pia.check_source ~source_name:orphan_main_path ~contents:orphan_main
       ~options:snippet_options ()
   with
  | Ok () -> check "orphan: allowed in default mode" true
  | Error diagnostics ->
      check "orphan: allowed in default mode" false;
      prerr_endline (Diagnostic.render_all diagnostics));
  match
    Pia.check_source ~source_name:orphan_main_path ~contents:orphan_main
      ~options:strict_options ()
  with
  | Ok () -> check "orphan: rejected in strict mode" false
  | Error diagnostics ->
      check "orphan: rejected in strict mode"
        (has_code "E_TRAIT_ORPHAN" diagnostics)

let test_dep_package_src () =
  let directory = Filename.temp_file "pia-dep-src" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let write_text path contents =
    let channel = open_out_bin path in
    Fun.protect
      ~finally:(fun () -> close_out_noerr channel)
      (fun () -> output_string channel contents)
  in
  let deps_dir = Filename.concat directory "deps" in
  let dep_dir = Filename.concat deps_dir "dep" in
  let dep_lib_dir = Filename.concat dep_dir "lib" in
  Sys.mkdir deps_dir 0o700;
  Sys.mkdir dep_dir 0o700;
  Sys.mkdir dep_lib_dir 0o700;
  (* The dependency's own import root is its [package] src, so its
     module `dep` lives at lib/dep.pia inside the package tree. *)
  write_text
    (Filename.concat dep_dir "pia.toml")
    "[package]\nname = \"dep\"\nversion = \"0.1.0\"\nsrc = \"lib\"\n";
  write_text
    (Filename.concat dep_lib_dir "dep.pia")
    "#[expose(greeting)]\n\ndef greeting() -> str:\n    return \"hi\"\n";
  write_text
    (Filename.concat directory "pia.toml")
    "[package]\n\
     name = \"demo\"\n\
     version = \"0.1.0\"\n\n\
     [dependencies]\n\
     dep = { path = \"deps/dep\" }\n";
  let main_path = Filename.concat directory "main.pia" in
  let main_source =
    "from std_io import print\n\
     from dep import greeting\n\n\
     def main() -> unit:\n\
    \    print(greeting())\n"
  in
  write_text main_path main_source;
  match Pia.Project.load_project_at directory with
  | Error diagnostics ->
      check "dep src: project loads" false;
      prerr_endline (Diagnostic.render_all diagnostics)
  | Ok project -> (
      match Pia.Project.write_lock project with
      | Error diagnostics ->
          check "dep src: lock writes" false;
          prerr_endline (Diagnostic.render_all diagnostics)
      | Ok () -> (
          match
            Pia.check_source ~source_name:main_path ~contents:main_source
              ~options:snippet_options ()
          with
          | Ok () -> check "dep src: import resolves under dep src" true
          | Error diagnostics -> (
              check "dep src: import resolves under dep src" false;
              prerr_endline (Diagnostic.render_all diagnostics);
              match
                Pia.build_source ~source_name:main_path ~contents:main_source
                  ~options:snippet_options ()
              with
              | Error diagnostics ->
                  check "dep src: builds" false;
                  prerr_endline (Diagnostic.render_all diagnostics)
              | Ok artifact ->
                  let log_path = artifact ^ ".test.log" in
                  let status =
                    Sys.command
                      (Filename.quote artifact ^ " > " ^ Filename.quote log_path
                     ^ " 2>&1")
                  in
                  let output =
                    let channel = open_in_bin log_path in
                    Fun.protect
                      ~finally:(fun () -> close_in_noerr channel)
                      (fun () ->
                        really_input_string channel (in_channel_length channel))
                  in
                  check "dep src: runs" (status = 0);
                  check_string "dep src: output" "hi\n" output)))

let () =
  Harness.finish
    [
      test_rejections;
      test_cross_module;
      test_contract;
      test_test_snapshots;
      test_formatter;
      test_cli_tools;
      test_c_backend;
      test_extended_c_backend;
      test_runtime_errors_catchable;
      test_tls_and_routes;
      test_generic_stdlib;
      test_stdlib_libraries;
      test_local_module_precedence;
      test_strict_c_warnings;
      test_bare_none;
      test_gated_primitives;
      test_lsp_protocol;
      test_dap_protocol;
      test_build_cache;
      test_user_c_link;
      test_pia_pion_program;
      test_gc_stress;
      test_piai_consumable;
      test_contract_roundtrip;
      test_piai_signing;
      test_piai_linking;
      test_piai_v2_linking;
      test_piai_generic_linking;
      test_piai_lifetime_linking;
      test_pia_lockfile;
      test_source_map;
      test_privileges;
      test_strict_and_transitive_lock;
      test_dep_package_src;
    ]
