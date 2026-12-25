module Diagnostic = Pia.Diagnostic
module Source_file = Pia.Source_file
module Span = Pia.Span
open Harness

let snippet_options =
  { Pia.Driver.default_options with Pia__Check_session.strict = false }

let test_core_language () =
  check_ok "records enums match guards fstrings and immutable lets"
    {pia|
#[expose(main)]

from std_io import print

record Config:
    host: str
    port: int = 443

enum Color:
    Red
    Blue(int, str)
    Green(name: str)

def classify(color: Color) -> str:
    match color:
        case Red:
            return "red"
        case Blue(n, s) if n > 0:
            return s
        case Blue(_, _):
            return "blue"
        case Green("x"):
            return "x"
        case _:
            return "other"

def main() -> unit:
    let cfg = Config(host="api.example.com")
    print(f"host={cfg.host} port={cfg.port}")
    print(classify(Blue(1, "ok")))
|pia};
  check_ok "control flow lists options results tuples bytes and shadowing"
    {pia|from std_io import print


def main() -> unit:
    let mut total = 0
    for item in [1, 2, 3]:
        total = total + item
    while total < 10:
        total = total + 1
    if total == 10:
        print("ten")
    elif total == 6:
        print("six")
    else:
        print("other")
    let total = total + 1
    match Some(total):
        case Some(value):
            print(value)
        case None:
            print(0)
    match Ok("ok"):
        case Ok(message):
            print(message)
        case Err(error):
            print(error)
    let pair = (1, "x")
    match pair:
        case (number, text):
            print(to_str(number) + text)
        case _:
            unit
    let raw = b"\x01\x02"
    print(len(raw) + total)
|pia}

let test_conditional_expression () =
  check_ok "conditional expression"
    "from std_io import print\n\n\
     def main() -> unit:\n\
    \    let x = \"yes\" if 1 == 1 else \"no\"\n\
    \    print(x)"

let test_declassify_named_arguments () =
  check_ok "declassify named reason and authority"
    "from std_io import print\n\n\
     #[data(secret)]\n\
     API_KEY = \"x\"\n\n\
     def main() -> unit:\n\
    \    print(declassify(API_KEY, reason=\"audit\", authority=\"owner\"))"

let test_language_extensions () =
  check_ok "recursive or-patterns guards exhaustiveness field assignment"
    {pia|from std_io import print


record User:
    name: str
    age: int

enum Shape:
    Empty
    One(int)
    Two(int, int)

def classify(shape: Shape) -> int:
    match shape:
        case Empty | One(_):
            return 0
        case Two(1 | 2, _):
            return 1
        case Two(_, _):
            return 2

def main() -> unit:
    let mut user = User(name="before", age=1)
    user.name = "after"
    user.age = user.age + 1
    print(user)
    print(classify(Two(1, 3)))
    match 2:
        case 1 | 2 | 3 if user.age == 2:
            print("or")
        case _:
            print("no")
|pia}

let test_named_payload_matching () =
  check_ok "named enum payload matching reorders fields"
    {pia|from std_io import print


enum Shape:
    Named(value: int, label: str, extra: bool)
    Other

def inspect(shape: Shape) -> int:
    match shape:
        case Named(label="x", value=number, extra=_):
            return number
        case Named(extra=_, label=_, value=number):
            return number + 1
        case Other:
            return 0

def main() -> unit:
    print(inspect(Named(value=2, label="x", extra=true)))
|pia};
  check_ok "named record exception matching reorders fields"
    {pia|from std_io import print


record Config:
    host: str
    port: int = 443

exception PermissionError(message: str, code: int)
exception Other

def main() -> unit:
    match Config(host="api", port=8080):
        case Config(port=port, host=host):
            print(host)
            print(port)
        case _:
            unit
    try:
        raise PermissionError("denied", 3)
    case PermissionError(code=code, message=message) if code > 0:
        print(message)
        print(code)
    case Other:
        unit
    case _:
        unit
|pia};
  expect_error "named matching rejects duplicate fields"
    "E_MATCH_PATTERN_FIELD_DUPLICATE"
    {pia|
record R:
    a: int
    b: int
def main() -> unit:
    match R(1, 2):
        case R(a=x, a=y, b=_):
            unit
        case _:
            unit
|pia};
  expect_error "named matching rejects unknown fields" "E_MATCH_PATTERN_FIELD"
    {pia|
record R:
    a: int
def main() -> unit:
    match R(1):
        case R(b=x):
            unit
        case _:
            unit
|pia};
  expect_error "named matching rejects type conflicts" "E_TYPE_MISMATCH"
    {pia|
record R:
    a: int
def main() -> unit:
    match R(1):
        case R(a="x"):
            unit
        case _:
            unit
|pia}

let test_first_class_functions () =
  check_ok "first-class function references calls shadowing"
    {pia|from std_io import print


def inc(x: int) -> int:
    return x + 1

def dec(x: int) -> int:
    return x - 1

def apply(f: int -> int, value: int) -> int:
    return f(value)

def main() -> unit:
    let f = inc
    let mut g = f
    g = dec
    print(apply(f, 1))
    print(g(1))
    let apply = 1
    let _unused = apply
|pia}

let test_string_builtins () =
  check_ok "pure string library"
    {pia|from std_io import print


from std_string import trim, lower, upper, starts_with, ends_with, replace, split, join

def main() -> unit:
    print(trim("  hello \n"))
    print(lower("AbC") + upper("aBc"))
    print(ends_with("hello", "lo"))
    print(starts_with("hello", "he"))
    print(replace("a,b,c", ",", "::"))
    print(split("a,b,,c", ","))
    print(join(["a", "b", "c"], " | "))
    print(len(split("a\0b", "\0")))
|pia};
  let parsed =
    Pia__Parser.parse_source ~file:"test.pia"
      {pia|#[expose(main)]
from std_io import print

from std_string import trim

def main() -> unit:
    print(trim(" x "))
|pia}
  in
  check "module attributes survive leading import"
    (List.exists
       (fun (attribute : Pia__Ast.attribute) -> attribute.name = "expose")
       parsed.attributes)

let test_type_aliases () =
  check_ok "type aliases nested expansion shadowing"
    {pia|from std_io import print


type UserId = int
type Pair = (int, str)
type MaybeUser = option[UserId]

def id(user: UserId) -> UserId:
    return user

def main() -> unit:
    let UserId = 1
    let pair: Pair = (UserId, "x")
    let maybe: MaybeUser = Some(id(UserId))
    print(pair)
    print(maybe)
|pia};
  check_ok "user-defined generic type aliases"
    {pia|from std_io import print


type Pair[A, B] = (A, B)
type Strings[T] = list[T]
type Maybe[T] = option[T]
type Boxed[T] = T

def main() -> unit:
    let pair: Pair[int, str] = (1, "x")
    let strings: Strings[int] = [1, 2]
    let value: Maybe[int] = Some(1)
    let boxed: Boxed[int] = 1
    print(pair)
    print(strings)
    print(value)
    print(boxed)
|pia};
  expect_error "generic alias duplicate type parameter" "E_TYPE_PARAM"
    "type Pair[T, T] = (T, T)";
  expect_error "generic alias unknown type parameter" "E_TYPE_UNKNOWN"
    "type Pair[T] = U";
  expect_error "generic alias arity" "E_TYPE_ARITY"
    "type Strings[T] = list[T]\n\n\
     def main() -> unit:\n\
    \    let x: Strings[int, str] = []\n\
    \    unit";
  expect_error "generic alias recursive rejected" "E_TYPE_ALIAS_CYCLE"
    "type Loop[T] = Loop[T]";
  expect_error "generic alias conflict" "E_TYPE_MISMATCH"
    "type Strings[T] = list[T]\n\n\
     def main() -> unit:\n\
    \    let x: Strings[int] = [\"x\"]\n\
    \    unit"

let test_index_assignment () =
  check_ok "mutable list element assignment"
    {pia|from std_io import print


def main() -> unit:
    let mut items = [1, 2, 3]
    let mut index = 0
    items[index] = items[index] + 10
    index = index + 1
    items[index] = index + 10
    print(items)
|pia}

let test_full_or_patterns () =
  check_ok "or-patterns shared bindings types order guard"
    {pia|from std_io import print


enum Shape:
    One(int)
    Two(int)
    Other

def main() -> unit:
    match One(1):
        case One(value) | Two(value):
            print(value)
        case Other:
            print(0)
    match Two(2):
        case One(value) | Two(value) if value == 2:
            print("guard")
        case _:
            print("no")
|pia};
  check_ok "nested shared or patterns constructor list tuple named"
    {pia|from std_io import print


enum Box:
    A(option[int])
    Named(value: int, label: int)

def main() -> unit:
    match [A(Some(1))]:
        case [A(Some(value) | Some(value))]:
            print(value)
        case _:
            unit
    match (1, 2):
        case (value | value, _):
            print(value)
    match A(Some(1)):
        case A(Some(value) | Some(value)) if value > 0:
            print(value)
        case _:
            unit
    match Named(1, 2):
        case Named(value=value | value, label=_):
            print(value)
        case _:
            unit
|pia};
  expect_error "nested or patterns reject mismatched bindings"
    "E_MATCH_PATTERN_VARS"
    {pia|from std_io import print


def main() -> unit:
    match [1]:
        case [left] | [right]:
            print(left)
        case _:
            unit
|pia}

let test_recursive_exhaustiveness () =
  check_ok "recursive constructor exhaustiveness"
    {pia|
enum Expr:
    Lit(int)
    Add(Expr, Expr)

record Config:
    value: int

def render(value: option[option[int]]) -> unit:
    match value:
        case None: unit
        case Some(None): unit
        case Some(Some(_)):
            unit

def render_expr(value: Expr) -> unit:
    match value:
        case Lit(_): unit
        case Add(Lit(_), _): unit
        case Add(_, _):
            unit

def render_or(value: option[int]) -> unit:
    match value:
        case None: unit
        case Some(0) | Some(1) | Some(_):
            unit

def main() -> unit:
    unit
|pia};
  expect_error "recursive constructor non exhaustive" "E_MATCH_NON_EXHAUSTIVE"
    {pia|
def main() -> unit:
    let value = Some(Some(1))
    match value:
        case None: unit
        case Some(Some(_)):
            unit
|pia};
  expect_error "nested constructor non exhaustive" "E_MATCH_NON_EXHAUSTIVE"
    {pia|
enum Expr:
    Lit(int)
    Add(Expr, Expr)
def main() -> unit:
    match Lit(1):
        case Lit(_): unit
        case Add(Lit(_), _):
            unit
|pia};
  check_ok "recursive list exhaustiveness"
    {pia|
def render(items: list[int]) -> unit:
    match items:
        case []: unit
        case [value]: unit
        case [first, second, ...rest]: unit

def render_nested(items: list[(int, int)]) -> unit:
    match items:
        case []: unit
        case [(left, right), ...rest]: unit
        case _:
            unit

def main() -> unit:
    unit
|pia};
  expect_error "recursive list non exhaustive missing singleton"
    "E_MATCH_NON_EXHAUSTIVE"
    {pia|
def render(items: list[int]) -> unit:
    match items:
        case []: unit
        case [first, second, ...rest]: unit
def main() -> unit:
    unit
|pia}

let test_rest_patterns () =
  check_ok "list rest patterns typecheck"
    {pia|from std_io import print


def render(items: list[int]) -> unit:
    match items:
        case [...all]:
            print(all)
        case [first, ...rest]:
            print(first)
            print(rest)
        case _:
            unit

def render_two(items: list[int]) -> unit:
    match items:
        case [first, second, ...rest]:
            print(first)
            print(second)
            print(rest)
        case _:
            print("other")

def main() -> unit:
    unit
|pia};
  expect_error "rest pattern rejects trailing items" "E_MATCH_PATTERN"
    {pia|
def main() -> unit:
    match [1]:
        case [...rest, last]:
            unit
        case _:
            unit
|pia};
  expect_error "rest pattern rejects element type conflict" "E_TYPE_MISMATCH"
    {pia|from std_io import print


def main() -> unit:
    match [1]:
        case [first, ...rest]:
            print(rest + ["x"])
        case _:
            unit
|pia};
  let directory =
    Filename.concat (Filename.get_temp_dir_name ()) "pia-rest-patterns"
  in
  if not (Sys.file_exists directory) then Sys.mkdir directory 0o700;
  let source_path = Filename.concat directory "main.pia" in
  let source =
    {pia|from std_io import print


def render(items: list[int]) -> unit:
    match items:
        case []:
            print("empty")
        case [first, ...rest]:
            print(first)
            print(rest)
        case _:
            unit

def render_two(items: list[int]) -> unit:
    match items:
        case [first, second, ...rest]:
            print(first)
            print(second)
            print(rest)
        case [...all]:
            print(all)
        case _:
            print("other")

def main() -> unit:
    render([])
    render([1])
    render([1, 2, 3])
    render_two([])
    render_two([1])
    render_two([1, 2])
    render_two([1, 2, 3, 4])
    match [1, 2]:
        case [1 | 2, ...rest]:
            print(rest)
        case _:
            unit
|pia}
  in
  match
    Pia.build_source ~source_name:source_path ~contents:source
      ~options:snippet_options ()
  with
  | Error diagnostics ->
      check "rest pattern generated C builds" false;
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
      check "rest pattern generated C builds" (Sys.file_exists artifact);
      check "rest pattern generated C runs" (status = 0);
      check_string "rest pattern generated C output"
        (String.concat "\n"
           [
             "empty";
             "1";
             "[]";
             "1";
             "[2, 3]";
             "[]";
             "[1]";
             "1";
             "2";
             "[]";
             "1";
             "2";
             "[3, 4]";
             "[2]";
             "";
           ])
        output;
      if status <> 0 then prerr_endline output

let test_generic_exceptions () =
  check_ok
    "user-defined generic exception construction matching payload inference"
    {pia|from std_io import print


exception Box[T](value: T, label: str)
exception One[T](T)
exception Either[T](left: T, right: T)

def main() -> unit:
    try:
        raise Box(value=1, label="x")
    case Box(value=value, label=label):
        print(value + 1)
        print(label)
    try:
        raise One("x")
    case One(value):
        print(value + "y")
    try:
        raise Either(1, 2)
    case Either(left=left, right=right):
        print(left + right)
    try:
        raise Box("x", "y")
    case Box(value=value, label=_):
        print(value + "z")
|pia};
  expect_error "generic exception duplicate type parameter" "E_TYPE_PARAM"
    "exception Box[T, T](T)";
  expect_error "generic exception unknown type parameter" "E_TYPE_UNKNOWN"
    "exception Box[T](U)";
  expect_error "generic exception payload conflict" "E_TYPE_MISMATCH"
    "exception Box[T](T, T)\n\n\
     def main()->unit:\n\
    \    try:\n\
    \        raise Box(1, \"x\")\n\
    \    case _:\n\
    \        unit";
  expect_error "generic exception matching conflict" "E_TYPE_MISMATCH"
    "exception Box[T](T)\n\n\
     def main()->unit:\n\
    \    try:\n\
    \        raise Box(1)\n\
    \    case Box(_):\n\
    \        1\n\
    \    case _:\n\
    \        \"x\""

let test_try_exceptions () =
  check_ok "try case nested payload guards shared or patterns return"
    {pia|from std_io import print


exception PermissionError(str, int)
exception Other

def inside_try() -> int:
    let mut changed = 1
    let result = try:
        changed = 2
        raise PermissionError("denied", 3)
    case PermissionError(message, code) if code > 0:
        print(message)
        changed + code
    case _:
        0
    return result

def main() -> unit:
    let mut value = 1
    let output = try:
        value = 2
        raise PermissionError("x", 4)
    case PermissionError("x", 1) | PermissionError("x", 4):
        value + 1
    case PermissionError(_, _):
        0
    case Other:
        0
    case _:
        print("unreached")
        0
    print(output)
    print(inside_try())
    let nested = try:
        try:
            raise Other
        case PermissionError(_, _):
            1
        case _:
            raise PermissionError("nested", 5)
    case PermissionError(message, code):
        print(message)
        code
    case Other:
        0
    case _:
        0
    print(nested)
|pia}

let test_errdefer () =
  let directory = Filename.temp_file "pia-errdefer" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "errdefer.pia" in
  let source =
    {pia|from std_io import print


exception E
exception F

def test(which: int) -> unit:
    errdefer:
        print("cleanup")
    print("start")
    if which == 1:
        raise E
    if which == 2:
        return
    print("normal")

def replacement() -> unit:
    errdefer:
        print("cleanup replace")
        raise F
    raise E

def nested() -> unit:
    errdefer:
        print("outer")
    errdefer:
        print("inner")
    raise E

def main() -> unit:
    test(0)
    try:
        test(1)
    case E:
        print("caught E")
    test(2)
    try:
        replacement()
    case F:
        print("caught replacement F")
    try:
        nested()
    case E:
        print("caught E")
|pia}
  in
  let source_channel = open_out_bin source_name in
  Fun.protect
    ~finally:(fun () -> close_out_noerr source_channel)
    (fun () -> output_string source_channel source);
  match
    Pia.build_source ~source_name ~contents:source ~options:snippet_options ()
  with
  | Error diagnostics ->
      check "errdefer generated C builds" false;
      prerr_endline (Diagnostic.render_all diagnostics)
  | Ok artifact ->
      let output_path = artifact ^ ".test.log" in
      let status =
        Sys.command
          (Filename.quote artifact ^ " > " ^ Filename.quote output_path
         ^ " 2>&1")
      in
      let output =
        let channel = open_in_bin output_path in
        Fun.protect
          ~finally:(fun () -> close_in_noerr channel)
          (fun () -> really_input_string channel (in_channel_length channel))
      in
      check "errdefer generated C builds" true;
      check "errdefer generated C runs" (status = 0);
      check_string "errdefer normal raise return replacement nested order"
        (String.concat "\n"
           [
             "start";
             "normal";
             "start";
             "cleanup";
             "caught E";
             "start";
             "cleanup replace";
             "caught replacement F";
             "inner";
             "outer";
             "caught E";
             "";
           ])
        output;
      if status <> 0 then prerr_endline output

let test_finally () =
  check_ok "finally checked"
    {pia|from std_io import print


exception E
def value() -> int:
    try:
        return 1
    case E:
        return 2
    finally:
        print("cleanup")
def main() -> unit:
    unit
|pia};
  let directory =
    Filename.concat (Filename.get_temp_dir_name ()) "pia-finally-tests"
  in
  if not (Sys.file_exists directory) then Sys.mkdir directory 0o700;
  let source_path = Filename.concat directory "main.pia" in
  let source =
    {pia|from std_io import print


exception E
exception F

def value() -> int:
    try:
        print("value body")
        return 7
    case E:
        return 8
    finally:
        print("value cleanup")

def called() -> unit:
    try:
        try:
            return
        case E:
            unit
        finally:
            print("called inner cleanup")
    case E:
        unit
    finally:
        print("called outer cleanup")

def main() -> unit:
    try:
        print("body")
        raise E
    case E:
        print("case")
    finally:
        print("cleanup")
    print(value())
    called()
    try:
        try:
            raise F
        case E:
            unit
        finally:
            print("inner finally")
    case F:
        print("outer caught")
    finally:
        print("outer finally")
|pia}
  in
  match
    Pia.build_source ~source_name:source_path ~contents:source
      ~options:snippet_options ()
  with
  | Error diagnostics ->
      check "finally generated C builds" false;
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
      check "finally generated C builds" (Sys.file_exists artifact);
      check "finally generated C runs" (status = 0);
      check_string "finally generated C output"
        (String.concat "\n"
           [
             "body";
             "case";
             "cleanup";
             "value body";
             "value cleanup";
             "7";
             "called inner cleanup";
             "called outer cleanup";
             "inner finally";
             "outer caught";
             "outer finally";
             "";
           ])
        output;
      if status <> 0 then prerr_endline output

let test_nested_field_assignment () =
  check_ok "nested mutable record field assignment"
    {pia|from std_io import print


record Inner:
    value: int
record Middle:
    inner: Inner
    name: str
record Outer:
    middle: Middle

def main() -> unit:
    let mut value = Outer(middle=Middle(inner=Inner(value=1), name="a"))
    value.middle.inner.value = 4
    value.middle.name = "b"
    print(value)
|pia}

let test_opaque () =
  check_ok "generic opaque nominal type inside defining module"
    {pia|
#[expose(Box, make, use)]

opaque Box[T]

def make[T](value: T) -> Box[T]:
    return Box()

def use[T](value: Box[T]) -> unit:
    unit

def main() -> unit:
    let value = make(1)
    use(value)
|pia};
  (match
     Pia.contract_source ~source_name:"test.pia"
       ~contents:
         "#[expose(Box, make)]\n\
          opaque Box[T]\n\
          def make[T](value: T) -> Box[T]:\n\
         \    return Box()"
       ~options:snippet_options ()
   with
  | Ok rendered ->
      check "generic opaque contract type params"
        (string_contains rendered "\"kind\":\"opaque\""
        && string_contains rendered "\"type_params\":[\"T\"]"
        && string_contains rendered "\"type_signature\":\"Box[T]\"")
  | Error diagnostics ->
      check "generic opaque contract type params" false;
      prerr_endline (Diagnostic.render_all diagnostics));
  check_ok "opaque nominal type inside defining module"
    {pia|
#[expose(Token, make, use)]

from std_io import print

opaque Token

def make() -> Token:
    return Token()

def use(value: Token) -> int:
    return 1

def main() -> unit:
    print(use(make()))
|pia};
  match
    Pia.contract_source ~source_name:"test.pia"
      ~contents:
        {pia|
#[expose(Token, make)]
opaque Token
def make() -> Token:
    return Token()
|pia}
      ~options:snippet_options ()
  with
  | Ok rendered ->
      check "opaque contract"
        (string_contains rendered "\"kind\":\"opaque\""
        && string_contains rendered "\"constructors\":[]")
  | Error diagnostics ->
      check "opaque contract" false;
      prerr_endline (Diagnostic.render_all diagnostics)

let test_redundant_cases () =
  expect_warning "case after wildcard is redundant" "E_MATCH_REDUNDANT_CASE"
    {pia|
def f(x: int) -> int:
    match x:
        case _:
            return 1
        case 3:
            return 3
|pia};
  expect_warning "constructor case subsumed by earlier constructor"
    "E_MATCH_REDUNDANT_CASE"
    {pia|
def f(x: option[int]) -> int:
    match x:
        case Some(_):
            return 1
        case Some(2):
            return 2
        case None:
            return 0
|pia};
  expect_warning "duplicate literal case" "E_MATCH_REDUNDANT_CASE"
    {pia|
def f(x: int) -> int:
    match x:
        case 1:
            return 1
        case 1:
            return 2
        case _:
            return 0
|pia};
  expect_no_warnings "guarded earlier case keeps later case reachable"
    {pia|
def f(x: bool) -> int:
    match x:
        case true if x:
            return 1
        case true:
            return 2
        case false:
            return 0
|pia};
  expect_no_warnings "distinct constructors are not redundant"
    {pia|
def f(x: option[int]) -> int:
    match x:
        case Some(2):
            return 2
        case Some(_):
            return 1
        case None:
            return 0
|pia}

let test_full_pattern_exhaustiveness () =
  expect_warning "bool union covers later wildcard" "E_MATCH_REDUNDANT_CASE"
    {pia|
def f(x: bool) -> int:
    match x:
        case true:
            return 1
        case false:
            return 0
        case _:
            return 2
|pia};
  expect_warning "option union covers later wildcard" "E_MATCH_REDUNDANT_CASE"
    {pia|
def f(x: option[int]) -> int:
    match x:
        case Some(_):
            return 1
        case None:
            return 0
        case _:
            return 2
|pia};
  expect_warning "int literal union covers later or-case"
    "E_MATCH_REDUNDANT_CASE"
    {pia|
def f(x: int) -> int:
    match x:
        case 0:
            return 0
        case 1:
            return 1
        case 0 | 1:
            return 2
        case _:
            return 3
|pia};
  expect_warning "nested payload union covers later constructor"
    "E_MATCH_REDUNDANT_CASE"
    {pia|
def f(x: option[bool]) -> int:
    match x:
        case Some(true):
            return 1
        case Some(false):
            return 2
        case Some(_):
            return 3
        case None:
            return 0
|pia};
  expect_no_warnings "partial scalar coverage is reachable"
    {pia|
def f(x: int) -> int:
    match x:
        case 0:
            return 0
        case 1:
            return 1
        case _:
            return 2
|pia};
  expect_error "int literals without wildcard are non-exhaustive"
    "E_MATCH_NON_EXHAUSTIVE"
    {pia|
def f(x: int) -> int:
    match x:
        case 0:
            return 0
        case 1:
            return 1
|pia};
  expect_error "str literal without wildcard is non-exhaustive"
    "E_MATCH_NON_EXHAUSTIVE"
    {pia|
def f(x: str) -> int:
    match x:
        case "a":
            return 1
|pia};
  expect_error "tuple missing one combination is non-exhaustive"
    "E_MATCH_NON_EXHAUSTIVE"
    {pia|
def f(x: (bool, bool)) -> int:
    match x:
        case (true, true):
            return 1
        case (true, false):
            return 2
        case (false, true):
            return 3
|pia};
  expect_error "nested payload literal gap is non-exhaustive"
    "E_MATCH_NON_EXHAUSTIVE"
    {pia|
def f(x: option[int]) -> int:
    match x:
        case Some(0):
            return 0
        case None:
            return 1
|pia}

let test_frontend_robustness () =
  (* Token-soup fuzz smoke: the lexer/parser/checker must always return a
     result (Ok or diagnostics), never raise an uncaught exception. *)
  let pieces =
    [|
      "def ";
      "main";
      "(";
      ")";
      "->";
      "int";
      ":";
      "return";
      "1";
      "+";
      "\"x\"";
      "match";
      "case";
      "_";
      "if";
      "else";
      "let";
      "mut";
      "=";
      "[";
      "]";
      "{";
      "}";
      "#[expose(main)]";
      "\n";
      "    ";
      "Some";
      "None";
      "|";
      "fn";
      "raise";
      "try";
      "assert";
      "true";
      "f\"{x}\"";
      "\\";
      "@";
      " ";
    |]
  in
  let seed = ref 0x2545F491 in
  let next_index bound =
    seed := ((!seed * 1103515245) + 12345) land 0x7FFFFFFF;
    (!seed lsr 8) mod bound
  in
  let generated =
    String.concat ""
      (List.init 40 (fun _ -> pieces.(next_index (Array.length pieces))))
  in
  let survived =
    List.init 300 (fun iteration ->
        let input =
          if iteration = 0 then generated
          else
            String.concat ""
              (List.init
                 (1 + next_index 24)
                 (fun _ -> pieces.(next_index (Array.length pieces))))
        in
        try
          match
            Pia.check_source ~source_name:"fuzz.pia" ~contents:input
              ~options:snippet_options ()
          with
          | Ok () -> true
          | Error _ -> true
        with _ -> false)
  in
  check "frontend survives token-soup inputs without raising"
    (List.for_all (fun ok -> ok) survived);
  (* Mutation fuzz over real sources: single-byte flips, deletions
     and truncations of shipped examples must always produce a
     result (Ok or diagnostics), never an uncaught exception. *)
  let root_directory =
    match Sys.getenv_opt "DUNE_SOURCEROOT" with
    | Some root -> root
    | None -> Sys.getcwd ()
  in
  let read_example name =
    let path = Filename.concat root_directory ("examples/" ^ name) in
    let channel = open_in_bin path in
    Fun.protect
      ~finally:(fun () -> close_in_noerr channel)
      (fun () -> really_input_string channel (in_channel_length channel))
  in
  let sources =
    List.filter_map
      (fun name ->
        try Some (name, read_example name) with Sys_error _ -> None)
      [ "hello.pia"; "matching.pia"; "generic.pia" ]
  in
  let mutation_charset =
    [| ' '; '\n'; '"'; '#'; '('; ')'; '['; ':'; 'a'; '0'; '_' |]
  in
  let mutate source =
    let length = String.length source in
    if length = 0 then source
    else
      let bytes = Bytes.of_string source in
      let mode = next_index 3 in
      (if mode = 0 then
         Bytes.set bytes (next_index length)
           mutation_charset.(next_index (Array.length mutation_charset))
       else if mode = 1 then
         let at = next_index length in
         let span = 1 + next_index 8 in
         for i = at to min (length - 1) (at + span - 1) do
           Bytes.set bytes i ' '
         done
       else
         let at = next_index length in
         for i = at to length - 1 do
           Bytes.set bytes i ' '
         done);
      Bytes.to_string bytes
  in
  let mutation_survived =
    List.concat_map
      (fun (name, source) ->
        List.init 25 (fun _ ->
            let input = mutate source in
            try
              match
                Pia.check_source ~source_name:name ~contents:input
                  ~options:snippet_options ()
              with
              | Ok () -> true
              | Error _ -> true
            with _ -> false))
      sources
  in
  check "frontend survives mutated real sources without raising"
    (mutation_survived <> [] && List.for_all (fun ok -> ok) mutation_survived)

let test_diagnostic_spans () =
  let render_of source =
    let path = Filename.temp_file "pia-span" ".pia" in
    let channel = open_out_bin path in
    Fun.protect
      ~finally:(fun () -> close_out_noerr channel)
      (fun () -> output_string channel source);
    let rendered =
      match
        Pia.check_source ~source_name:path ~contents:source
          ~options:snippet_options ()
      with
      | Ok () -> ""
      | Error diagnostics -> Diagnostic.render_all diagnostics
    in
    (try Sys.remove path with Sys_error _ -> ());
    rendered
  in
  let lex_rendered =
    render_of "def main() -> unit:\n    let x = 1e\n    unit"
  in
  check "lex error diagnostic carries E_LEX_BAD_NUMBER with caret"
    (string_contains lex_rendered "E_LEX_BAD_NUMBER"
    && string_contains lex_rendered "^");
  let parse_rendered = render_of "def main( -> unit:\n    unit" in
  check "parse error diagnostic carries a caret under the source"
    (string_contains parse_rendered "E_PARSE"
    && string_contains parse_rendered "^");
  let type_rendered = render_of "def f() -> int:\n    return \"x\"" in
  check "type error diagnostic spans the declaration"
    (string_contains type_rendered "E_TYPE_MISMATCH"
    && string_contains type_rendered "^^^");
  let let_rendered =
    render_of "def main() -> unit:\n    let x: int = \"hello\"\n    print(x)"
  in
  check "let annotation error anchors at the let statement"
    (string_contains let_rendered "E_TYPE_MISMATCH"
    && string_contains let_rendered ":2:"
    && string_contains let_rendered "let x");
  check "let value error anchors at the value expression"
    (string_contains let_rendered ":2:18");
  let index_rendered =
    render_of "def main() -> unit:\n    let xs = [1, 2, 3]\n    xs[\"nope\"]"
  in
  check "index argument error anchors at the subexpression"
    (string_contains index_rendered "E_TYPE_MISMATCH"
    && string_contains index_rendered ":3:")

let test_multi_error_recovery () =
  expect_errors "independent function errors reported together"
    [ "E_TYPE_MISMATCH"; "E_TYPE_MISMATCH"; "E_TYPE_MISMATCH" ]
    {pia|
def a() -> int:
    return "x"

def b() -> int:
    return true

def c(value: int) -> int:
    return value + "y"

def main() -> unit:
    unit
|pia}

let test_literal_synthetic_fill () =
  check_ok "literal arguments keep types without identity-table reads"
    {pia|
def id[T](value: T) -> T:
    return value

def main() -> unit:
    let a = id(1)
    let b = id("s")
    let c = id(true)
    let d = id(1.5)
    let xs = [1, 2, 3]
    let ys = ["a", "b"]
    unit
|pia}

let test_synthetic_callee_from_registry () =
  check_ok "callee types derived from registry for plain and builtin calls"
    {pia|
def inc(value: int) -> int:
    return value + 1

def main() -> unit:
    let direct = inc(41)
    let via_local = inc
    let indirect = via_local(1)
    let n = len([1, 2, 3])
    unit
|pia}

let test_qualified_registry_fill () =
  check_ok "qualified registry variables derive types without table reads"
    {pia|
from std_math import clamp

def inc(value: int) -> int:
    return value + 1

def main() -> unit:
    let f = clamp
    let clamped = f(99, 0, 10)
    let ys = [clamped, inc(1)]
    unit
|pia};
  check_ok "qualified generic function value keeps recorded instantiation"
    {pia|
from std_list import map

def inc(value: int) -> int:
    return value + 1

def main() -> unit:
    let g = map
    let ys = g(inc, [1, 2])
    unit
|pia}

let test_variable_types_from_env () =
  check_ok "local variable types come from env, registry names from registry"
    {pia|
def inc(value: int) -> int:
    return value + 1

def main() -> unit:
    let shout = fn(text: str): text + "!"
    let local_inc = inc
    let a: int = local_inc(41)
    let b: str = shout("hi")
    unit
|pia};
  check_ok "shadowed builtin name as local value keeps local type"
    {pia|
def main() -> unit:
    let len = fn(text: str): text + "?"
    let out: str = len("x")
    unit
|pia}

let test_deterministic_types_synthetic_fill () =
  check_ok "fstring and comparison types are deterministic in fill"
    {pia|
def main() -> unit:
    let text = f"value={1 + 1}"
    let flag = (1 < 2) and (3 == 3) or not false
    let member = 2 in [1, 2, 3]
    let xs = [text, "other"]
    let n = len(xs)
    unit
|pia}

let test_list_tuple_types_from_children () =
  check_ok "list and tuple types derive from filled children"
    {pia|
def first_of(pair: (int, str)) -> int:
    match pair:
        case (n, _):
            return n

def main() -> unit:
    let empty_ints: list[int] = []
    let nested = [[1, 2], [3]]
    let pair = first_of((41, "x"))
    let mixed = [pair, len(nested)]
    unit
|pia}

let test_call_arguments_from_filled_children () =
  check_ok "call argument types derive from filled children"
    {pia|
def twice(value: int) -> int:
    return value * 2

def pair_up(left: int, right: int) -> (int, int):
    return (left, right)

def main() -> unit:
    let values = [1, 2, 3]
    let n = len(values)
    let total = twice(n + len(values))
    let pair = pair_up(twice(n), len([n, 2]))
    let text = f"{total}"
    unit
|pia}

let test_generic_indirect_callee_fill () =
  check_ok "generic and indirect callees derive types without table fallback"
    {pia|
def apply[T](value: T, transform: T -> T) -> T:
    return transform(value)

def add_one(value: int) -> int:
    return value + 1

def make_adder(amount: int) -> int -> int:
    return fn(value: int): value + amount

def main() -> unit:
    let values = [1, 2]
    let doubled = apply(1 + 2, fn(item: int): item * 2)
    let adder = make_adder(doubled)
    let via_call = make_adder(1)(len(values))
    let picked = (add_one if len(values) > 0 else adder)(via_call)
    let text = apply("a", fn(part: str): part + "!")
    unit
|pia}

let test_composite_types_from_children () =
  check_ok
    "binary, unary, conditional and index types derive from filled children"
    {pia|
def main() -> unit:
    let values = [10, 20]
    let first = values[0]
    let text = "abc"[1]
    let raw = b"\x01\x02"
    let byte_value = raw[0]
    let computed = first + values[1] * 2 - 6 / 2 % 3
    let negated = -computed
    let chosen = (negated if len(text) > 0 else values[1])
    let list_value = [chosen, first][0]
    let text_value = [text, "z"][1]
    let total = -chosen + list_value
    unit
|pia}

let test_field_constructor_types_from_children () =
  check_ok
    "field and constructor types derive from filled children without table"
    {pia|
record Box[T]:
    value: T

enum Choice:
    Empty
    Full(item: int, label: str)

def unwrap(box: Box[str]) -> str:
    return box.value

def main() -> unit:
    let numbers = Box(41)
    let text = unwrap(Box("ok"))
    let first = numbers.value + 1
    let choice = Full(item=first, label=text)
    let maybe = Some(first)
    let result = Ok(text)
    match choice:
        case Empty:
            unit
        case Full(item=value, label=name):
            let combined = value + len(name)
            unit
    match maybe:
        case Some(value):
            unit
        case None:
            unit
    match result:
        case Ok(value):
            unit
        case Err(message):
            unit
    unit
|pia}

let test_call_match_try_closure_types_from_children () =
  check_ok
    "call match try raise and closure types derive without table fallback"
    {pia|
exception Boom

def id[T](value: T) -> T:
    return value

def apply_twice[T](value: T, f: T -> T) -> T:
    return f(f(value))

def probe(value: int) -> int:
    let inc = fn(amount: int):
        amount + 1
    return try:
        match value:
            case 0:
                inc(1)
            case _:
                raise Boom
    case Boom:
        inc(2)
    finally:
        id("cleanup")

def main() -> unit:
    let nested = id(id(41))
    let doubled = apply_twice(nested, fn(x: int) -> int:
        return x + x)
    let picked = match [doubled]:
        case [only]:
            only
        case []:
            0
        case [first, second, ...rest]:
            first + second + len(rest)
    let attempted = try:
        picked + len("abc")
    case Boom:
        0
    unit
|pia}

let test_bare_assert_statement () =
  check_ok "bare assert statement in case body"
    {pia|
def f(x: option[int]) -> int:
    match x:
        case Some(value):
            assert value > 0
            return value
        case None:
            return 0
|pia};
  expect_error "bare assert requires bool condition" "E_TYPE_MISMATCH"
    {pia|
def main() -> unit:
    assert 1
|pia}

let test_generic_closures () =
  let directory = Filename.temp_file "pia-generic-closures" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "generic_closures.pia" in
  let source =
    {pia|from std_io import print


trait Sized:
    def size(value: Self) -> int

impl Sized for int:
    def size(value: int) -> int:
        return 3

def main() -> unit:
    let id = fn[T](value: T) -> T:
        return value
    print(id(1))
    print(id("hello"))
    let show = fn[T: Show](value: T) -> str:
        return to_str(value)
    print(show(42))
    print(show("x"))
    let pair = fn[T](a: T, b: T) -> T:
        return b
    let later = pair(1)
    print(later(2))
    let echo = fn[T: Sized](value: T) -> int:
        return size(value)
    print(echo(1))
|pia}
  in
  match
    Pia.build_source ~source_name ~contents:source ~options:snippet_options ()
  with
  | Error diagnostics ->
      check "generic closures build" false;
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
      check_string "generic closures output"
        (String.concat "\n" [ "1"; "hello"; "42"; "x"; "2"; "3"; "" ])
        output;
      check "generic closures run" (status = 0);
      if status <> 0 then prerr_endline output;
      Sys.remove artifact;
      expect_error "constrained generic closure partial application rejected"
        "E_TYPE_ARITY"
        {pia|
trait Sized:
    def size(value: Self) -> int

impl Sized for int:
    def size(value: int) -> int:
        return 3

def main() -> unit:
    let pick = fn[T: Sized](a: T, b: T) -> T:
        return a
    let later = pick(1)
|pia}

let test_list_comprehensions () =
  check_ok "comprehension over literal list typechecks"
    {pia|
def main() -> unit:
    let doubled = [x * 2 for x in [1, 2, 3]]
    let evens = [x for x in [1, 2, 3, 4] if x % 2 == 0]
    let labels = [s + "!" for s in ["a", "b"]]
    let nested = [[y for y in [x, x + 1]] for x in [1, 5]]
    let empty = [x for x in []]
|pia};
  expect_error "comprehension element type mismatch rejected" "E_TYPE_MISMATCH"
    {pia|
def main() -> unit:
    let values: list[str] = [x + 1 for x in [1, 2]]
|pia};
  let directory = Filename.temp_file "pia-comprehensions" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "comprehensions.pia" in
  let source =
    {pia|from std_io import print


def main() -> unit:
    print([x * 2 for x in [1, 2, 3]])
    print([x for x in [1, 2, 3, 4] if x % 2 == 0])
    let base = 100
    print([x + base for x in [1, 2] if x != 1])
    print([s + "!" for s in ["a", "b"]])
    print([[y for y in [x, x + 1]] for x in [1, 5]])
    print([x for x in []])
    let values = [x + 1 for x in [1, 2, 3] if x != 2]
    print(values)
|pia}
  in
  match
    Pia.build_source ~source_name ~contents:source ~options:snippet_options ()
  with
  | Error diagnostics ->
      check "list comprehensions build" false;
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
      check_string "list comprehensions output"
        (String.concat "\n"
           [
             "[2, 4, 6]";
             "[2, 4]";
             "[102]";
             "[a!, b!]";
             "[[1, 2], [5, 6]]";
             "[]";
             "[2, 4]";
             "";
           ])
        output;
      check "list comprehensions run" (status = 0);
      if status <> 0 then prerr_endline output;
      Sys.remove artifact

let test_derived_types () =
  expect_error "derive(show) on secret type is rejected" "E_DERIVE_SECRET"
    {pia|
#[data(secret)]
#[derive(show)]
record KeyData:
    raw: str
|pia};
  expect_error "derive(eq) with function field is rejected" "E_DERIVE"
    {pia|
#[derive(eq)]
record Wrapper:
    callback: int -> int
|pia};
  expect_error "derive(show) on opaque type is rejected" "E_DERIVE"
    {pia|
#[derive(show)]
opaque Token
|pia};
  let directory = Filename.temp_file "pia-derived" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "derived.pia" in
  let source =
    {pia|from std_io import print


#[derive(show, eq)]
record Point:
    x: int
    y: int

#[derive(show)]
record Labelled:
    name: str
    point: Point

#[derive(show)]
enum Shape:
    Dot
    Circle(radius: int)
    Pair(a: int, b: str)

def render[T: Show](value: T) -> str:
    return to_str(value)

def same[T: Eq](left: T, right: T) -> bool:
    return left == right

def main() -> unit:
    print(render(Point(x=1, y=2)))
    print(render(Labelled(name="origin", point=Point(x=0, y=0))))
    print(render(Circle(radius=3)))
    print(render(Dot))
    print(render(Pair(a=1, b="s")))
    print(same(Point(x=1, y=2), Point(x=1, y=2)))
    print(same(Point(x=1, y=2), Point(x=1, y=3)))
    print(to_str(Point(x=5, y=6)))
|pia}
  in
  match
    Pia.build_source ~source_name ~contents:source ~options:snippet_options ()
  with
  | Error diagnostics ->
      check "derived types build" false;
      prerr_endline (Diagnostic.render_all diagnostics)
  | Ok artifact -> (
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
      check_string "derived types output"
        (String.concat "\n"
           [
             "Point(x=1, y=2)";
             "Labelled(name=origin, point=Point(x=0, y=0))";
             "Circle(3)";
             "Dot";
             "Pair(1, s)";
             "true";
             "false";
             "Point(x=5, y=6)";
             "";
           ])
        output;
      check "derived types run" (status = 0);
      if status <> 0 then prerr_endline output;
      Sys.remove artifact;
      match
        Pia.contract_source ~source_name
          ~contents:
            {pia|
#[expose(Point)]

#[derive(show, eq)]
record Point:
    x: int
    y: int
|pia}
          ~options:snippet_options ()
      with
      | Error _ -> check "derive contract renders derive payload" false
      | Ok rendered ->
          check "derive contract renders derive payload"
            (string_contains rendered "\"derive\":[\"show\",\"eq\"]"))

let test_native_collections () =
  check_ok "native collection literals typecheck"
    {pia|
def main() -> unit:
    let m = {"a": 1, "b": 2}
    let s = set["x", "y"]
    let a = array[1, 2, 3]
    let empty_map: map[str, int] = {}
    let empty_set: set[int] = set[]
    let empty_array: array[int] = array[]
|pia};
  check_ok "native collection typed parameters typecheck"
    {pia|
def total(m: map[str, int]) -> int:
    let mut sum = 0
    for k in m:
        sum = sum + m[k]
    return sum

def bump(values: array[int], tags: set[str]) -> int:
    return len(values) + len(tags)
|pia};
  expect_error "set is not indexable" "E_TYPE_MISMATCH"
    {pia|
def main() -> unit:
    let s = set[1, 2]
    let _ = s[0]
|pia};
  expect_error "map index key type is checked" "E_TYPE_MISMATCH"
    {pia|
def main() -> unit:
    let m = {"a": 1}
    let _ = m[1]
|pia};
  expect_error "heterogeneous array literal is rejected" "E_TYPE_MISMATCH"
    {pia|
def main() -> unit:
    let a = array[1, "x"]
|pia};
  expect_error "function map key rejected" "E_TYPE_CONSTRAINT"
    {pia|
def main() -> unit:
    let m = {fn(x: int) -> int: x: 1}
|pia};
  expect_error "set plus list is rejected" "E_TYPE_MISMATCH"
    {pia|
def main() -> unit:
    let s = set["a"]
    let _ = s + [1]
|pia};
  let directory = Filename.temp_file "pia-native-collections" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "collections.pia" in
  let source =
    {pia|from std_io import print


def main() -> unit:
    let mut scores = {"ana": 10, "bob": 7}
    print(scores)
    print(scores["ana"])
    print("bob" in scores)
    print("cy" in scores)
    scores["bob"] = 9
    print(scores)
    print(len(scores))
    let merged = scores + {"ana": 11, "cy": 5}
    print(merged)
    print(scores == {"bob": 9, "ana": 10})
    let tags = set["red", "blue", "red"]
    print(tags)
    print(len(tags))
    print("red" in tags)
    print(tags + set["green"])
    print(tags == set["blue", "red"])
    let mut coords = array[1, 2, 3]
    print(coords)
    coords[1] = 20
    print(coords + array[4])
    print(coords == array[1, 20, 3])
    for key in merged:
        print(key)
    for tag in tags:
        print(tag)
    let doubled = [scores[k] * 2 for k in scores]
    print(doubled)
    let empty_map: map[str, int] = {}
    let empty_set: set[int] = set[]
    let empty_array: array[int] = array[]
    print(len(empty_map) + len(empty_set) + len(empty_array))
    print(empty_map)
    print(empty_set)
|pia}
  in
  match
    Pia.build_source ~source_name ~contents:source ~options:snippet_options ()
  with
  | Error diagnostics ->
      check "native collections build" false;
      prerr_endline (Diagnostic.render_all diagnostics)
  | Ok artifact -> (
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
      check_string "native collections output"
        (String.concat "\n"
           [
             "{ana: 10, bob: 7}";
             "10";
             "true";
             "false";
             "{ana: 10, bob: 9}";
             "2";
             "{ana: 11, bob: 9, cy: 5}";
             "true";
             "{red, blue}";
             "2";
             "true";
             "{red, blue, green}";
             "true";
             "[1, 2, 3]";
             "[1, 20, 3, 4]";
             "true";
             "ana";
             "bob";
             "cy";
             "red";
             "blue";
             "[20, 18]";
             "0";
             "{}";
             "{}";
             "";
           ])
        output;
      check "native collections run" (status = 0);
      if status <> 0 then prerr_endline output;
      Sys.remove artifact;
      match
        Pia.contract_source ~source_name
          ~contents:
            {pia|
#[expose(total)]

def total(m: map[str, int]) -> int:
    return len(m)
|pia}
          ~options:snippet_options ()
      with
      | Error _ -> check "native map type renders in contract" false
      | Ok rendered ->
          check "native map type renders in contract"
            (string_contains rendered "map[str, int]"))

let test_fn_mut_params () =
  check_ok "fn mut param assignment typechecks"
    {pia|
def main() -> unit:
    let f = fn(mut n: int) -> int:
        n = n + 1
        return n
|pia};
  check_ok "fn mut param with default and generic typechecks"
    {pia|
def main() -> unit:
    let g = fn[T: Show](mut v: T = "x") -> T:
        return v
|pia};
  expect_error "fn plain param assignment is rejected" "E_MUTABILITY"
    {pia|
def main() -> unit:
    let f = fn(n: int) -> int:
        n = n + 1
        return n
|pia};
  expect_error "fn mut param assignment type is checked" "E_TYPE_MISMATCH"
    {pia|
def main() -> unit:
    let f = fn(mut n: int) -> int:
        n = "s"
        return n
|pia};
  let directory = Filename.temp_file "pia-fn-mut" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "fnmut.pia" in
  let source =
    {pia|from std_io import print


def main() -> unit:
    let counter = fn(mut n: int) -> int:
        n = n + 1
        n = n * 10
        return n
    print(counter(4))
    let acc = fn(mut total: int, step: int) -> int:
        total = total + step
        return total
    print(acc(10, 5))
    let with_default = fn(mut n: int = 3) -> int:
        n = n + 1
        return n
    print(with_default())
    print(with_default(10))
    let make_inner = fn(mut outer: int) -> (int -> int):
        return fn(x: int) -> int:
            outer = outer + x
            return outer
    let inner = make_inner(100)
    print(inner(1))
    print(inner(2))
    let rec countdown = fn(mut n: int) -> int:
        if n <= 0:
            return 0
        n = n - 1
        return countdown(n) + 1
    print(countdown(3))
    let generic = fn[U: Show](mut v: U) -> U:
        return v
    print(generic("static"))
|pia}
  in
  match
    Pia.build_source ~source_name ~contents:source ~options:snippet_options ()
  with
  | Error diagnostics ->
      check "fn mut params build" false;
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
      check_string "fn mut params output"
        (String.concat "\n"
           [ "50"; "15"; "4"; "11"; "101"; "103"; "3"; "static"; "" ])
        output;
      check "fn mut params run" (status = 0);
      if status <> 0 then prerr_endline output;
      Sys.remove artifact

let test_unsafe_ffi () =
  check_ok "extern call inside unsafe block typechecks"
    {pia|
#[privileges(ffi.native)]
#[extern(pia_len_value)]
extern def c_len(values: list[int]) -> int

def main() -> unit:
    with unsafe: Unsafe:
        let _ = c_len([1, 2])
|pia};
  expect_error "extern call outside unsafe block is rejected" "E_UNSAFE"
    {pia|
#[privileges(ffi.native)]
#[extern(pia_len_value)]
extern def c_len(values: list[int]) -> int

def main() -> unit:
    let _ = c_len([1])
|pia};
  expect_error "extern function as value is rejected" "E_UNSAFE"
    {pia|
#[privileges(ffi.native)]
extern def c_len(values: list[int]) -> int

def main() -> unit:
    with unsafe: Unsafe:
        let f = c_len
|pia};
  expect_error "generic extern declaration is rejected" "E_FFI"
    {pia|
extern def c_id[T](value: T) -> T
|pia};
  expect_error "extern declaration outside ffi layer is rejected" "E_FFI"
    {pia|
#[extern(pia_len_value)]
extern def c_len(values: list[int]) -> int

def main() -> unit:
    unit
|pia};
  check_ok "ffi layer safe wrapper callable outside unsafe block"
    {pia|
module UnsafeFFI:
    #[expose(len_value)]
    #[privileges(ffi.native)]
    #[extern(pia_len_value)]
    extern def c_len(values: list[int]) -> int

    def len_value(values: list[int]) -> int:
        with unsafe: Unsafe:
            let count = c_len(values)
            return count

def main() -> unit:
    let _ = UnsafeFFI.len_value([1, 2, 3])
    unit
|pia};
  check_ok "legacy unsafe.ffi alias satisfies ffi layer"
    {pia|
#[privileges(unsafe.ffi)]
#[extern(pia_len_value)]
extern def c_len(values: list[int]) -> int

def main() -> unit:
    with unsafe: Unsafe:
        let _ = c_len([1])
|pia};
  expect_error "caller without ffi.native cannot call ffi wrapper"
    "E_PRIVILEGE_MISSING_CALLER"
    {pia|
module UnsafeFFI:
    #[expose(len_value)]
    #[privileges(ffi.native)]
    #[extern(pia_len_value)]
    extern def c_len(values: list[int]) -> int

    def len_value(values: list[int]) -> int:
        with unsafe: Unsafe:
            let count = c_len(values)
            return count

#[privileges(stdio.print)]
def main() -> unit:
    let _ = UnsafeFFI.len_value([1])
    unit
|pia};
  let directory = Filename.temp_file "pia-ffi" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "ffi.pia" in
  let source =
    {pia|#[privileges(ffi.native, stdio.print)]
from std_io import print

#[extern(pia_len_value)]
extern def c_len(values: list[int]) -> int

#[extern(pia_to_str)]
extern def c_text(value: int) -> str

opaque Handle

#[extern(pia_clone)]
extern def make_handle(raw: int) -> Handle

def main() -> unit:
    with unsafe: Unsafe:
        print(c_len([10, 20, 30]))
        print(c_text(42))
        let h = make_handle(7)
        print(h == make_handle(7))
|pia}
  in
  match
    Pia.build_source ~source_name ~contents:source ~options:snippet_options ()
  with
  | Error diagnostics ->
      check "unsafe ffi builds" false;
      prerr_endline (Diagnostic.render_all diagnostics)
  | Ok artifact -> (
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
      check_string "unsafe ffi output"
        (String.concat "\n" [ "3"; "42"; "true"; "" ])
        output;
      check "unsafe ffi run" (status = 0);
      if status <> 0 then prerr_endline output;
      Sys.remove artifact;
      match
        Pia.contract_source ~source_name
          ~contents:
            {pia|
#[expose(c_len)]
#[privileges(ffi.native)]

#[extern(pia_len_value)]
extern def c_len(values: list[int]) -> int
|pia}
          ~options:snippet_options ()
      with
      | Error _ -> check "extern renders in contract" false
      | Ok rendered ->
          check "extern renders in contract"
            (string_contains rendered "\"extern\":\"pia_len_value\""))

let test_linear_types () =
  check_ok "linear value moved exactly once typechecks"
    {pia|
#[linear]
record Token:
    raw: int

def take(token: Token) -> int:
    return token.raw

def read_raw['a](token: Token) -> int:
    let r = &'a token
    let v = r.raw
    return token.raw + v

def bump['a](token: Token) -> int:
    let m = &'a mut token
    m.raw = m.raw + 1
    return token.raw

def index_first['a](values: list[int]) -> int:
    let r = &'a values
    return r[0]

def main() -> unit:
    let t = Token(raw=1)
    let n = take(t)
|pia};
  check_ok "linear value borrowed by clone and equality typechecks"
    {pia|
from std_io import print

#[linear]
record Token:
    raw: int

def main() -> unit:
    let t = Token(raw=1)
    print(clone(t).raw)
    print(t == Token(raw=1))
    print(t.raw)
|pia};
  check_ok "linear reassignment revives obligations"
    {pia|
from std_io import print

#[linear]
record Token:
    raw: int

def main() -> unit:
    let mut t = Token(raw=1)
    print(t.raw)
    t = Token(raw=2)
    print(t.raw)
|pia};
  expect_error "linear value used twice is rejected" "E_LINEAR"
    {pia|
from std_io import print

#[linear]
record Token:
    raw: int

def main() -> unit:
    let t = Token(raw=1)
    print(t.raw + t.raw)
|pia};
  expect_error "unused linear value is rejected" "E_LINEAR"
    {pia|
from std_io import print

#[linear]
record Token:
    raw: int

def main() -> unit:
    let t = Token(raw=1)
    print(0)
|pia};
  expect_error "linear value shadowed before use is rejected" "E_LINEAR"
    {pia|
from std_io import print

#[linear]
record Token:
    raw: int

def main() -> unit:
    let t = Token(raw=1)
    let t = Token(raw=2)
    print(t.raw)
|pia};
  expect_error "unused linear parameter is rejected" "E_LINEAR"
    {pia|
#[linear]
record Token:
    raw: int

def f(token: Token) -> int:
    return 0
|pia};
  expect_error "linear value used in loop is rejected" "E_LINEAR"
    {pia|
from std_io import print

#[linear]
record Token:
    raw: int

def main() -> unit:
    let t = Token(raw=1)
    while t.raw > 0:
        print(t.raw)
|pia};
  expect_error "linear attribute on function is rejected" "E_LINEAR"
    {pia|
#[linear]
def f() -> unit:
    unit
|pia};
  check_ok "borrow region allows repeated linear reads"
    {pia|
from std_io import print

#[linear]
record Token:
    raw: int

def main() -> unit:
    let t = Token(raw=7)
    borrow t:
        print(t.raw)
        print(t.raw + 1)
    print(t.raw)
|pia};
  check_ok "borrow region allows linear reads in loops"
    {pia|
from std_io import print

#[linear]
record Token:
    raw: int

def main() -> unit:
    let mut n = 0
    let v = Token(raw=5)
    borrow v:
        while n < 3:
            print(v.raw)
            n = n + 1
    print(v.raw)
|pia};
  expect_error "borrow of unknown variable is rejected" "E_LINEAR"
    {pia|
#[linear]
record Token:
    raw: int

def main() -> unit:
    borrow missing:
        unit
|pia};
  expect_error "borrowed-only linear value is never used" "E_LINEAR"
    {pia|
from std_io import print

#[linear]
record Token:
    raw: int

def main() -> unit:
    let t = Token(raw=1)
    borrow t:
        print(t.raw)
|pia};
  check_ok "linear moved in both if branches typechecks"
    {pia|
from std_io import print

#[linear]
record Token:
    raw: int

def take(token: Token) -> int:
    return token.raw

def main() -> unit:
    let t = Token(raw=1)
    if true:
        print(take(t))
    else:
        print(take(t))
|pia};
  check_ok "linear shadow in inner block restores outer binding"
    {pia|
from std_io import print

#[linear]
record Token:
    raw: int

def take(token: Token) -> int:
    return token.raw

def main() -> unit:
    let u = Token(raw=2)
    if true:
        let u = Token(raw=9)
        print(take(u))
    print(take(u))
|pia};
  check_ok "linear used in both conditional arms typechecks"
    {pia|
from std_io import print

#[linear]
record Token:
    raw: int

def take(token: Token) -> int:
    return token.raw

def main() -> unit:
    let t = Token(raw=1)
    let n = take(t) if true else take(t)
    print(n)
|pia};
  expect_error "linear moved on one path only is rejected at later use"
    "E_LINEAR"
    {pia|
from std_io import print

#[linear]
record Token:
    raw: int

def take(token: Token) -> int:
    return token.raw

def main() -> unit:
    let t = Token(raw=1)
    if true:
        print(take(t))
    print(take(t))
|pia};
  expect_error "linear moved on one path only is rejected at drop" "E_LINEAR"
    {pia|
from std_io import print

#[linear]
record Token:
    raw: int

def take(token: Token) -> int:
    return token.raw

def main() -> unit:
    let t = Token(raw=1)
    if true:
        print(take(t))
    print(0)
|pia};
  expect_error "linear used under and is partial" "E_LINEAR"
    {pia|
from std_io import print

#[linear]
record Token:
    raw: int

def take(token: Token) -> int:
    return token.raw

def main() -> unit:
    let t = Token(raw=1)
    let loud = true and take(t) > 0
    print(loud)
    print(take(t))
|pia};
  check_ok "mut borrow allows assignment to immutable binding"
    {pia|
from std_io import print

#[linear]
record Token:
    raw: int

def take(token: Token) -> int:
    return token.raw

def main() -> unit:
    let t = Token(raw=1)
    borrow mut t as writing:
        t = Token(raw=2)
        t.raw = 3
        print(t.raw)
    print(take(t))
|pia};
  check_ok "shared borrow inside mut borrow typechecks"
    {pia|
from std_io import print

#[linear]
record Token:
    raw: int

def take(token: Token) -> int:
    return token.raw

def main() -> unit:
    let u = Token(raw=10)
    borrow mut u:
        borrow u:
            print(u.raw)
        u.raw = 11
    print(take(u))
|pia};
  expect_error "assignment inside shared borrow is rejected" "E_MUTABILITY"
    {pia|
#[linear]
record Token:
    raw: int

def main() -> unit:
    let t = Token(raw=1)
    borrow t:
        t = Token(raw=2)
|pia};
  expect_error "double mut borrow is rejected" "E_LINEAR"
    {pia|
#[linear]
record Token:
    raw: int

def main() -> unit:
    let t = Token(raw=1)
    borrow mut t:
        borrow mut t:
            unit
|pia};
  expect_error "mut borrow inside shared borrow is rejected" "E_LINEAR"
    {pia|
#[linear]
record Token:
    raw: int

def main() -> unit:
    let t = Token(raw=1)
    borrow t:
        borrow mut t:
            unit
|pia};
  expect_error "borrow after move is rejected" "E_LINEAR"
    {pia|
#[linear]
record Token:
    raw: int

def take(token: Token) -> int:
    return token.raw

def main() -> unit:
    let t = Token(raw=1)
    let _ = take(t)
    borrow t:
        let _ = t.raw
|pia};
  expect_error "duplicate borrow region name is rejected" "E_LINEAR"
    {pia|
#[linear]
record Token:
    raw: int

def main() -> unit:
    let t = Token(raw=1)
    let u = Token(raw=2)
    borrow t as region:
        borrow u as region:
            unit
|pia};
  check_ok "typed lifetime borrow regions typecheck"
    {pia|
from std_io import print

#[linear]
record Token:
    raw: int

def read_twice['a](token: Token) -> int:
    borrow token as 'a:
        print(token.raw)
    return token.raw

def mutate['a](token: Token) -> int:
    borrow mut token as 'a:
        token.raw = token.raw + 1
    return token.raw

def main() -> unit:
    let t = Token(raw=5)
    print(read_twice(t))
    print(mutate(Token(raw=7)))
|pia};
  check_ok "closure capturing borrowed value called inside region"
    {pia|
from std_io import print

#[linear]
record Token:
    raw: int

def run['a](token: Token) -> int:
    borrow token as 'a:
        let read = fn() -> int:
            return token.raw
        print(read())
    return token.raw

def main() -> unit:
    let t = Token(raw=9)
    print(run(t))
|pia};
  check_ok "borrow region lifetime inferred from body"
    {pia|
record Token:
    raw: int

def f(token: Token) -> int:
    borrow token as 'zzz:
        let _ = token.raw
    return token.raw
|pia};
  expect_error "closure escaping typed borrow region is rejected" "E_BORROW"
    {pia|
#[linear]
record Token:
    raw: int

def make['a](token: Token):
    borrow token as 'a:
        return fn() -> int:
            return token.raw
|pia};
  expect_error "duplicate lifetime parameter is rejected" "E_BORROW"
    {pia|
def f['a, 'a](x: int) -> int:
    return x
|pia};
  expect_error "lifetime parameter with constraint is rejected" "E_BORROW"
    {pia|
def f['a: Show](x: int) -> int:
    return x
|pia};
  check_ok "lifetime bounds allow ref shortening (bracket)"
    {pia|
record Token:
    raw: int

def read_short['short](r: &'short Token) -> int:
    return r.raw

def pass_through['long: 'short, 'short](token: Token) -> int:
    let r = &'long token
    return read_short(r)

def get_ref['long: 'short, 'short](token: Token) -> &'short Token:
    borrow token as 'long:
        return &'short token

def shorten['long: 'short, 'short](r: &'long Token) -> &'short Token:
    return r
|pia};
  check_ok "lifetime bounds allow ref shortening (where, transitive)"
    {pia|
record Token:
    raw: int

def shorten['a, 'b, 'c](r: &'a Token) -> &'c Token where 'a: 'b, 'b: 'c:
    return r
|pia};
  expect_error "ref creation past borrow lifetime without bound" "E_BORROW"
    {pia|
record Token:
    raw: int

def get_ref['long, 'short](token: Token) -> &'short Token:
    borrow token as 'long:
        return &'short token
|pia};
  expect_error "returning longer ref as shorter without bound" "E_TYPE_MISMATCH"
    {pia|
record Token:
    raw: int

def shorten['long, 'short](r: &'long Token) -> &'short Token:
    return r
|pia};
  expect_error "lifetime bound on unknown lifetime" "E_BORROW"
    {pia|
def f['a: 'zzz](x: int) -> int:
    return x
|pia};
  check_ok "signature lifetime inference in def and closures"
    {pia|
record Token:
    raw: int

def read_it(r: &'a Token) -> int:
    return r.raw

def id_ref(r: &'x Token) -> &'a Token where 'x: 'a:
    return r

def via_id['x: 'a, 'a](t: Token) -> int:
    let r = &'x t
    let g = fn(rr: &'a Token) -> int:
        return rr.raw
    return read_it(id_ref(r)) + g(id_ref(r))
|pia};
  check_ok "body lifetime inference in def and closures"
    {pia|
record Token:
    raw: int

def f(token: Token) -> int:
    let r = &'a token
    borrow token as 'b:
        let _ = token.raw
    return r.raw

def g(token: Token) -> int:
    let inner = fn() -> int:
        let r = &'z token
        return r.raw
    return inner()
|pia};
  check_ok "bare lifetime atom in body annotation is inferred"
    {pia|
record Box['a, T]:
    value: T

record Token:
    raw: int

def f(token: Token) -> int:
    let b: Box['q, int] = Box(value=1)
    return token.raw + b.value
|pia};
  check_ok "elided lifetimes in annotations and creation"
    {pia|
record Token:
    raw: int

def read_it(r: &Token) -> int:
    return r.raw

def bump(r: &mut Token) -> int:
    r.raw = r.raw + 1
    return r.raw

def main() -> unit:
    let mut t = Token(raw=5)
    let m = &mut t
    let _ = read_it(&t)
    let _ = bump(m)
|pia};
  check_ok "lifetime inference in type declarations"
    {pia|
record Box['a, T]:
    value: T

record Holder:
    item: Box['q, int]

def f(h: Holder) -> int:
    return h.item.value
|pia};
  (match
     Pia.contract_source ~source_name:"test.pia"
       ~contents:
         {pia|
#[expose(run)]

def run['a: 'b, 'b](x: int) -> int:
    return x
|pia}
       ~options:snippet_options ()
   with
  | Error _ -> check "contract renders lifetime bounds" false
  | Ok rendered ->
      check "contract renders lifetime bounds"
        (string_contains rendered
           "\"lifetime_bounds\":[{\"from\":\"'a\",\"to\":\"'b\"}]"));
  check_ok "lifetime bounds shorten named type arguments"
    {pia|
record Box['a, T]:
    value: T

def widen['long: 'short, 'short](box: Box['long, int]) -> Box['short, int]:
    return box
|pia};
  expect_error "named lifetime mismatch without bound rejected" "E_BORROW"
    {pia|
record Box['a, T]:
    value: T

def widen['long, 'short](box: Box['long, int]) -> Box['short, int]:
    return box
|pia};
  check_ok "spawn of non-capturing thunk inside typed region"
    {pia|
from std_io import print

#[linear]
record Token:
    raw: int

def run['a](token: Token) -> int:
    borrow token as 'a:
        let _ = spawn(fn() -> unit:
            print(0))
        print(token.raw)
    return token.raw
|pia};
  expect_error "closure stored in field escapes typed borrow" "E_BORROW"
    {pia|
#[linear]
record Token:
    raw: int

record Holder:
    job: unit -> int

def run['a](token: Token) -> int:
    let mut holder = Holder(job=fn(_u: unit) -> int: return 0)
    borrow token as 'a:
        holder.job = fn(_u: unit) -> int:
            return token.raw
    return token.raw
|pia};
  expect_error "spawned thunk capturing borrowed value escapes" "E_BORROW"
    {pia|
from std_io import print

#[linear]
record Token:
    raw: int

def run['a](token: Token) -> int:
    borrow token as 'a:
        let _ = spawn(fn() -> unit:
            print(token.raw))
    return token.raw
|pia};
  (match
     Pia.contract_source ~source_name:"test.pia"
       ~contents:
         {pia|
#[expose(run)]

def run['a](x: int) -> int:
    return x
|pia}
       ~options:snippet_options ()
   with
  | Error _ -> check "contract renders lifetime params" false
  | Ok rendered ->
      check "contract renders lifetime params"
        (string_contains rendered "\"lifetime_params\":[\"'a\"]"));
  check_ok "reference creation and deref reads typecheck"
    {pia|
#[linear]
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
|pia};
  check_ok "reference lifetime inferred from body"
    {pia|
record Token:
    raw: int

def f(token: Token) -> int:
    let r = &'zzz token
    return r.raw
|pia};
  expect_error "field assignment through shared reference is rejected"
    "E_MUTABILITY"
    {pia|
#[linear]
record Token:
    raw: int

def f['a](token: Token) -> int:
    let r = &'a token
    r.raw = 2
    return token.raw
|pia};
  expect_error "mut reference while borrowed is rejected" "E_BORROW"
    {pia|
#[linear]
record Token:
    raw: int

def f['a](token: Token) -> int:
    borrow token as 'a:
        let m = &'a mut token
        m.raw = 2
    return token.raw
|pia};
  expect_error "reference outliving declared lifetimes is rejected" "E_BORROW"
    {pia|
#[linear]
record Token:
    raw: int

def f(token: Token):
    let g = fn['b]() -> &'b Token:
        return &'b token
    return g()
|pia};
  check_ok "whole-value assignment through mut reference typechecks"
    {pia|from std_io import print

#[linear]
record Token:
    raw: int

def replace['a](token: Token) -> int:
    let m = &'a mut token
    *m = Token(raw=42)
    print(m.raw)
    return token.raw
|pia};
  check_ok "deref read expression typechecks"
    {pia|
record Token:
    raw: int

def f['a](token: Token) -> int:
    let r = &'a token
    return (*r).raw
|pia};
  expect_error "reference to a field is rejected" "E_BORROW"
    {pia|
record Token:
    raw: int

def f['a](token: Token) -> int:
    let r = &'a token.raw
    return r
|pia};
  expect_error "reference to an index is rejected" "E_BORROW"
    {pia|
def f['a](values: list[int]) -> int:
    let r = &'a values[0]
    return r
|pia};
  expect_error "deref assignment through shared reference is rejected"
    "E_MUTABILITY"
    {pia|
#[linear]
record Token:
    raw: int

def f['a](token: Token) -> int:
    let r = &'a token
    *r = Token(raw=2)
    return token.raw
|pia};
  expect_error "deref assignment escaping typed borrow is rejected" "E_BORROW"
    {pia|
#[linear]
record Token:
    raw: int

def f['a](token: Token):
    let mut slot = fn(_u: unit) -> int: return 0
    let m = &'a mut slot
    borrow token as 'a:
        *m = fn(_u: unit) -> int: return token.raw
    return slot
|pia};
  check_ok "lifetime arguments on named types typecheck"
    {pia|
from std_io import print

record Box['a, T]:
    value: T

def unwrap['a](box: Box['a, int]) -> int:
    return box.value

def main() -> unit:
    let b = Box(value=42)
    print(unwrap(b))
|pia};
  expect_error "lifetime argument outliving declared lifetimes is rejected"
    "E_BORROW"
    {pia|
record Box['a, T]:
    value: T

def make(token: int):
    let g = fn['b]() -> Box['b, int]:
        return Box(value=token)
    return g()
|pia};
  check_ok "bare lifetime atom in signature annotation inferred"
    {pia|
record Box['a, T]:
    value: T

def f(box: Box['zzz, int]) -> int:
    return box.value
|pia};
  let directory = Filename.temp_file "pia-linear" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "linear.pia" in
  let source =
    {pia|from std_io import print


#[linear]
record Token:
    raw: int

#[linear]
enum Session:
    Open(id: int)
    Closed

def take(token: Token) -> int:
    return token.raw

def read_raw['a](token: Token) -> int:
    let r = &'a token
    let v = r.raw
    return token.raw + v

def bump['a](token: Token) -> int:
    let m = &'a mut token
    m.raw = m.raw + 1
    return token.raw

def index_first['a](values: list[int]) -> int:
    let r = &'a values
    return r[0]

def replace['a](token: Token) -> int:
    let m = &'a mut token
    *m = Token(raw=42)
    print(m.raw)
    return token.raw

def main() -> unit:
    let t = Token(raw=1)
    print(take(t))
    let u = Token(raw=2)
    print(clone(u).raw)
    let v = u
    print(v.raw)
    let w = Token(raw=3)
    print(w == Token(raw=3))
    print(w.raw)
    let s = Open(id=5)
    match s:
        case Open(id):
            print(id)
        case Closed:
            print(0)
    print(read_raw(Token(raw=5)))
    let t = Token(raw=7)
    print(bump(t))
    print(index_first([9, 8]))
    print(replace(Token(raw=7)))
|pia}
  in
  match
    Pia.build_source ~source_name ~contents:source ~options:snippet_options ()
  with
  | Error diagnostics ->
      check "linear types build" false;
      prerr_endline (Diagnostic.render_all diagnostics)
  | Ok artifact -> (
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
      check_string "linear types output"
        (String.concat "\n"
           [ "1"; "2"; "2"; "true"; "3"; "5"; "10"; "8"; "9"; "42"; "42"; "" ])
        output;
      check "linear types run" (status = 0);
      if status <> 0 then prerr_endline output;
      Sys.remove artifact;
      let deref_directory = Filename.temp_file "pia-deref" ".pia" in
      Sys.remove deref_directory;
      Sys.mkdir deref_directory 0o700;
      let deref_source_name = Filename.concat deref_directory "deref.pia" in
      let deref_source =
        {pia|from std_io import print

record Token:
    raw: int

def replace_and_read['a](token: Token) -> int:
    let m = &'a mut token
    print((*m).raw)
    *m = Token(raw=42)
    print((*m).raw)
    print(token.raw)
    m.raw = 9
    return token.raw

def main() -> unit:
    let mut n = 41
    let r = &'a mut n
    print(*r + 1)
    print(replace_and_read(Token(raw=1)))
|pia}
      in
      match
        Pia.build_source ~source_name:deref_source_name ~contents:deref_source
          ~options:snippet_options ()
      with
      | Error diagnostics ->
          check "deref read builds" false;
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
          check_string "deref read output"
            (String.concat "\n" [ "42"; "1"; "42"; "42"; "9"; "" ])
            output;
          check "deref read run" (status = 0);
          if status <> 0 then prerr_endline output;
          Sys.remove artifact)

let test_serialization () =
  check_ok "serialize primitives and composites typechecks"
    {pia|
def main() -> unit:
    let _ = serialize(1)
    let _ = serialize("x")
    let _ = serialize([1, 2])
    let _ = serialize({"a": 1})
    let _ = serialize(set[1, 2])
    let _ = serialize(array[1, 2])
    let _ = serialize(Some("x"))
    let r: result[int, str] = Ok(1)
    let _ = serialize(r)
|pia};
  check_ok "deserialize into annotated option typechecks"
    {pia|
def main() -> unit:
    let parsed: option[list[int]] = deserialize("[i:1,i:2]")
|pia};
  expect_error "secret values are not serializable" "E_SERIALIZE"
    {pia|
#[data(secret)]
record Key:
    raw: str

def main() -> unit:
    let _ = serialize(Key(raw="x"))
|pia};
  expect_error "linear values are not serializable" "E_SERIALIZE"
    {pia|
#[linear]
record Token:
    raw: int

def main() -> unit:
    let t = Token(raw=1)
    let _ = serialize(t)
|pia};
  expect_error "opaque values are not serializable" "E_SERIALIZE"
    {pia|
opaque Handle

def main() -> unit:
    let _ = serialize(Handle)
|pia};
  expect_error "function values are not serializable" "E_SERIALIZE"
    {pia|
def main() -> unit:
    let _ = serialize(fn(x: int) -> int: x)
|pia};
  expect_error "serialize of type parameter is rejected" "E_SERIALIZE"
    {pia|
def wrap[T](value: T) -> str:
    return serialize(value)
|pia};
  expect_error "deserialize into secret type is rejected" "E_SERIALIZE"
    {pia|
#[data(secret)]
record Key:
    raw: str

def main() -> unit:
    let parsed: option[Key] = deserialize("s:\"x\"")
|pia};
  let directory = Filename.temp_file "pia-serialization" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "serialization.pia" in
  let source =
    {pia|from std_io import print


record Point:
    x: int
    label: str

enum Shape:
    Dot
    Circle(radius: int)

enum Weird:
    Some(v: int)
    None
    Ok(v: str)
    Err(code: int)

def show_point(p: Point) -> str:
    return to_str(p.x) + ":" + p.label

def describe(w: Weird) -> str:
    match w:
        case Weird.Some(v):
            return "some:" + to_str(v)
        case Weird.None:
            return "none"
        case Weird.Ok(v):
            return "ok:" + v
        case Weird.Err(code):
            return "err:" + to_str(code)

def main() -> unit:
    let p = Point(x=3, label="hi, \"there\"")
    let text = serialize(p)
    print(text)
    match deserialize(text):
        case Some(restored):
            print(show_point(restored))
            print(restored == p)
        case None:
            print("bad")
    let values: list[int] = [1, 2, 3]
    print(serialize(values))
    let parsed_values: option[list[int]] = deserialize(serialize(values))
    match parsed_values:
        case Some(restored):
            print(restored)
        case None:
            print("bad")
    let parsed_bad: option[list[int]] = deserialize("[i:1,s:\"x\"]")
    match parsed_bad:
        case Some(_restored):
            print("unsound")
        case None:
            print("rejected")
    let maybe: option[str] = Some("hey")
    print(serialize(maybe))
    let parsed_maybe: option[option[str]] = deserialize(serialize(maybe))
    match parsed_maybe:
        case Some(restored):
            print(restored)
        case None:
            print("bad")
    let scores = {"ana": 10}
    print(serialize(scores))
    let parsed_scores: option[map[str, int]] = deserialize(serialize(scores))
    match parsed_scores:
        case Some(restored):
            print(restored["ana"])
        case None:
            print("bad")
    let shape: Shape = Circle(radius=5)
    print(serialize(shape))
    match deserialize(serialize(shape)):
        case Some(restored):
            print(restored == shape)
        case None:
            print("bad")
    let empty_text: option[int] = deserialize("not-valid")
    print(empty_text)
    let parsed_weird: option[Weird] = deserialize("{\"$enum\":\"Some\",\"args\":[i:41]}")
    match parsed_weird:
        case Some(restored):
            print(to_str(restored))
            print(serialize(restored))
        case None:
            print("bad")
    let parsed_ok: option[Weird] = deserialize("{\"$enum\":\"Ok\",\"args\":[s:\"fine\"]}")
    match parsed_ok:
        case Some(restored):
            print(to_str(restored))
        case None:
            print("bad")
    let legacy_opt: option[option[int]] = deserialize("{\"$some\":i:3}")
    print(legacy_opt)
    print(describe(Weird.Some(v=41)))
    print(describe(Weird.None))
    print(describe(Weird.Ok(v="fine")))
    print(describe(Weird.Err(code=7)))
    let roundtrip: option[Weird] = deserialize(serialize(Weird.Some(v=3)))
    match roundtrip:
        case Some(restored):
            print(describe(restored))
        case None:
            print("bad")
|pia}
  in
  match
    Pia.build_source ~source_name ~contents:source ~options:snippet_options ()
  with
  | Error diagnostics ->
      check "serialization builds" false;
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
      check_string "serialization output"
        (String.concat "\n"
           [
             "{\"$record\":\"Point\",\"x\":i:3,\"label\":s:\"hi, \
              \\\"there\\\"\"}";
             "3:hi, \"there\"";
             "true";
             "[i:1,i:2,i:3]";
             "[1, 2, 3]";
             "rejected";
             "{\"$enum\":\"Some\",\"args\":[s:\"hey\"]}";
             "Some(hey)";
             "{\"$map\":[[s:\"ana\",i:10]]}";
             "10";
             "{\"$enum\":\"Circle\",\"args\":[i:5]}";
             "true";
             "None";
             "Some(41)";
             "{\"$enum\":\"Some\",\"args\":[i:41]}";
             "Ok(fine)";
             "Some(Some(3))";
             "some:41";
             "none";
             "ok:fine";
             "err:7";
             "some:3";
             "";
           ])
        output;
      check "serialization run" (status = 0);
      if status <> 0 then prerr_endline output;
      Sys.remove artifact

let test_async_spawn_slice () =
  check_ok "spawn and block_on typecheck"
    {pia|
def main() -> unit:
    let id = spawn(fn() -> unit: unit)
    block_on(id)
|pia};
  expect_error "spawn with non-unit thunk is rejected" "E_ASYNC"
    {pia|
def main() -> unit:
    let _ = spawn(fn(x: int) -> int: x)
|pia};
  expect_error "spawn with generic thunk is rejected" "E_ASYNC"
    {pia|
def main() -> unit:
    let _ = spawn(fn[T]() -> unit: unit)
|pia};
  expect_error "spawn inside pure function is rejected" "E_PURE_VIOLATION"
    {pia|
#[effect(pure)]
def f() -> unit:
    let _ = spawn(fn() -> unit: unit)
|pia};
  check_ok "spawn_value and await typecheck"
    {pia|
from std_io import print

def main() -> unit:
    let a = spawn_value(fn() -> int: 40 + 2)
    print(await(a))
    print(await(a))
|pia};
  check_ok "spawn_scope with awaited futures typechecks"
    {pia|
from std_io import print

def main() -> unit:
    spawn_scope:
        let x = spawn_value(fn() -> int: 1)
        spawn(fn() -> unit: print(0))
        print(await(x))
|pia};
  expect_error "unawaited future in spawn_scope is rejected" "E_ASYNC"
    {pia|
def main() -> unit:
    spawn_scope:
        let x = spawn_value(fn() -> int: 1)
|pia};
  expect_error "return inside spawn_scope is rejected" "E_ASYNC"
    {pia|
def main() -> unit:
    spawn_scope:
        return ()
|pia};
  expect_error "await on non-future is rejected" "E_ASYNC"
    {pia|
def main() -> unit:
    let _ = await(3)
|pia};
  check_ok "channel send and recv typecheck"
    {pia|
def main() -> unit:
    let ch: channel[int] = channel()
    send(ch, 1)
    let _ = recv(ch)
|pia};
  expect_error "channel send type mismatch is rejected" "E_TYPE_MISMATCH"
    {pia|
def main() -> unit:
    let ch: channel[int] = channel()
    send(ch, "x")
|pia};
  expect_error "channel send inside pure function is rejected"
    "E_PURE_VIOLATION"
    {pia|
#[effect(pure)]
def f(ch: channel[int]) -> unit:
    send(ch, 1)
|pia};
  check_ok "async def declaration and await typecheck"
    {pia|
async def greet(name: str) -> str:
    return "hello " + name

def main() -> unit:
    let _ = await(greet("world"))
|pia};
  expect_error "async def in trait impl is rejected" "E_ASYNC"
    {pia|
trait R:
    def render(value: Self) -> str

impl R for int:
    async def render(value: int) -> str:
        return "x"
|pia};
  expect_error "pure async def is rejected" "E_PURE_VIOLATION"
    {pia|
#[effect(pure)]
async def f() -> int:
    return 1
|pia};
  check_ok "recv_blocking and close typecheck"
    {pia|
def main() -> unit:
    let ch: channel[int] = channel()
    close(ch)
    let _ = recv_blocking(ch)
|pia};
  expect_error "recv_blocking on non-channel is rejected" "E_TYPE_MISMATCH"
    {pia|
def main() -> unit:
    let _ = recv_blocking(3)
|pia};
  check_ok "cancel accepts task ids and futures"
    {pia|
def main() -> unit:
    let fut = spawn_value(fn() -> int: 1)
    cancel(fut)
    cancel(0)
|pia};
  check_ok "select over channel, future, and default typechecks"
    {pia|
def main() -> unit:
    let ch: channel[int] = channel()
    let fut = spawn_value(fn() -> int: 1)
    select:
        case v = recv(ch):
            let _ = v
        case w = await(fut):
            let _ = w
        case default:
            unit
|pia};
  expect_error "select with duplicate default is rejected" "E_ASYNC"
    {pia|
def main() -> unit:
    select:
        case default:
            unit
        case default:
            unit
|pia};
  expect_error "select recv on non-variable is rejected" "E_ASYNC"
    {pia|
def main() -> unit:
    select:
        case v = recv(channel()):
            let _ = v
|pia};
  let directory = Filename.temp_file "pia-async-spawn" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "spawn.pia" in
  let source =
    {pia|from std_io import print


def main() -> unit:
    let mut total = 0
    let add_one = fn() -> unit:
        total = total + 1
    let first = spawn(fn() -> unit:
        total = total + 10)
    let second = spawn(add_one)
    block_on(second)
    block_on(first)
    print(total)
    print(first)
    print(second)
    let answer = spawn_value(fn() -> int: 40 + 2)
    print(await(answer))
    spawn_scope:
        let x = spawn_value(fn() -> int: 1)
        spawn(fn() -> unit:
            total = total + 5)
        print(await(x))
    print(total)
|pia}
  in
  match
    Pia.build_source ~source_name ~contents:source ~options:snippet_options ()
  with
  | Error diagnostics ->
      check "async spawn builds" false;
      prerr_endline (Diagnostic.render_all diagnostics)
  | Ok artifact -> (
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
      check_string "async spawn output"
        (String.concat "\n" [ "11"; "0"; "1"; "42"; "1"; "16"; "" ])
        output;
      check "async spawn run" (status = 0);
      if status <> 0 then prerr_endline output;
      Sys.remove artifact;
      let bad_source = {pia|
def main() -> unit:
    block_on(3)
|pia} in
      match
        Pia.build_source ~source_name ~contents:bad_source
          ~options:snippet_options ()
      with
      | Error diagnostics ->
          check "async spawn unknown id builds then fails at runtime" false;
          prerr_endline (Diagnostic.render_all diagnostics)
      | Ok artifact -> (
          let status =
            Sys.command
              ("timeout 60 " ^ Filename.quote artifact ^ " > /dev/null 2>&1")
          in
          check "async spawn unknown id fails at runtime" (status <> 0);
          Sys.remove artifact;
          let chan_source =
            {pia|from std_io import print


def main() -> unit:
    let ch: channel[int] = channel()
    match recv(ch):
        case Some(_v):
            print("unexpected")
        case None:
            print("empty")
    send(ch, 40)
    send(ch, 2)
    match recv(ch):
        case Some(v):
            print(v)
        case None:
            print("bad")
    match recv(ch):
        case Some(v):
            print(v)
        case None:
            print("bad")
    let jobs: channel[str] = channel()
    let work = fn() -> int:
        send(jobs, "job")
        return 7
    spawn_scope:
        let producer = spawn_value(work)
        print(await(producer))
        match recv(jobs):
            case Some(v):
                print(v)
            case None:
                print("bad")
|pia}
          in
          match
            Pia.build_source ~source_name ~contents:chan_source
              ~options:snippet_options ()
          with
          | Error diagnostics ->
              check "channels build" false;
              prerr_endline (Diagnostic.render_all diagnostics)
          | Ok artifact -> (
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
                  (fun () ->
                    really_input_string channel (in_channel_length channel))
              in
              check_string "channels output"
                (String.concat "\n" [ "empty"; "40"; "2"; "7"; "job"; "" ])
                output;
              check "channels run" (status = 0);
              if status <> 0 then prerr_endline output;
              Sys.remove artifact;
              let asyncdef_source =
                {pia|from std_io import print


async def greet(name: str, punct: str = "!") -> str:
    return "hello " + name + punct

async def countdown(n: int) -> int:
    if n <= 0:
        return 0
    let rest = countdown(n - 1)
    return await(rest) + 1

async def ident[T](value: T) -> T:
    return value

def main() -> unit:
    let a = greet("world")
    let b = greet(name="pia", punct="?")
    print(await(a))
    print(await(b))
    print(await(countdown(3)))
    print(await(ident(42)))
    print(await(ident("x")))
|pia}
              in
              match
                Pia.build_source ~source_name ~contents:asyncdef_source
                  ~options:snippet_options ()
              with
              | Error diagnostics ->
                  check "async def builds" false;
                  prerr_endline (Diagnostic.render_all diagnostics)
              | Ok artifact -> (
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
                      (fun () ->
                        really_input_string channel (in_channel_length channel))
                  in
                  check_string "async def output"
                    (String.concat "\n"
                       [ "hello world!"; "hello pia?"; "3"; "42"; "x"; "" ])
                    output;
                  check "async def run" (status = 0);
                  if status <> 0 then prerr_endline output;
                  Sys.remove artifact;
                  let par_source =
                    {pia|from std_io import print


def main() -> unit:
    let mut a = 0
    let mut b = 0
    let work_a = fn() -> int:
        a = 40
        return 2
    let work_b = fn() -> int:
        b = 5
        return 3
    let fa = spawn_value(work_a)
    let fb = spawn_value(work_b)
    print(await(fa) + await(fb))
    print(a + b)
    let ch: channel[int] = channel()
    let send10 = fn() -> int:
        send(ch, 10)
        return 0
    let send32 = fn() -> int:
        send(ch, 32)
        return 0
    let p1 = spawn_value(send10)
    let p2 = spawn_value(send32)
    let _ = await(p1)
    let _ = await(p2)
    let mut sum = 0
    match recv(ch):
        case Some(v):
            sum = sum + v
        case None:
            print("bad")
    match recv(ch):
        case Some(v):
            sum = sum + v
        case None:
            print("bad")
    print(sum)
|pia}
                  in
                  match
                    Pia.build_source ~source_name ~contents:par_source
                      ~options:snippet_options ()
                  with
                  | Error diagnostics ->
                      check "parallel spawn builds" false;
                      prerr_endline (Diagnostic.render_all diagnostics)
                  | Ok artifact -> (
                      let run_with env_prefix name =
                        let log_path = artifact ^ "." ^ name ^ ".log" in
                        let status =
                          Sys.command
                            (env_prefix ^ "timeout 60 "
                           ^ Filename.quote artifact ^ " > "
                           ^ Filename.quote log_path ^ " 2>&1")
                        in
                        let output =
                          let channel = open_in_bin log_path in
                          Fun.protect
                            ~finally:(fun () -> close_in_noerr channel)
                            (fun () ->
                              really_input_string channel
                                (in_channel_length channel))
                        in
                        check_string
                          ("parallel spawn output (" ^ name ^ ")")
                          (String.concat "\n" [ "5"; "45"; "42"; "" ])
                          output;
                        check ("parallel spawn run (" ^ name ^ ")") (status = 0);
                        if status <> 0 then prerr_endline output
                      in
                      run_with "" "parallel";
                      run_with "PIA_COOPERATIVE=1 " "cooperative";
                      Sys.remove artifact;
                      let cancel_source =
                        {pia|from std_io import print


def main() -> unit:
    let mut ran = 0
    let work = fn() -> unit:
        ran = ran + 1
    let id = spawn(work)
    cancel(id)
    block_on(id)
    print(ran)
    let self_work = fn() -> int:
        cancel(1)
        let _text = to_str([1, 2, 3])
        ran = ran + 100
        return 5
    let fut = spawn_value(self_work)
    block_on(fut)
    print(ran)
|pia}
                      in
                      match
                        Pia.build_source ~source_name ~contents:cancel_source
                          ~options:snippet_options ()
                      with
                      | Error diagnostics ->
                          check "cooperative cancel builds" false;
                          prerr_endline (Diagnostic.render_all diagnostics)
                      | Ok artifact -> (
                          let log_path = artifact ^ ".test.log" in
                          let status =
                            Sys.command
                              ("PIA_COOPERATIVE=1 timeout 60 "
                             ^ Filename.quote artifact ^ " > "
                             ^ Filename.quote log_path ^ " 2>&1")
                          in
                          let output =
                            let channel = open_in_bin log_path in
                            Fun.protect
                              ~finally:(fun () -> close_in_noerr channel)
                              (fun () ->
                                really_input_string channel
                                  (in_channel_length channel))
                          in
                          check_string "cooperative cancel output"
                            (String.concat "\n" [ "0"; "0"; "" ])
                            output;
                          check "cooperative cancel run" (status = 0);
                          if status <> 0 then prerr_endline output;
                          Sys.remove artifact;
                          let par_cancel_source =
                            {pia|
def main() -> unit:
    let churn = fn() -> int:
        let mut total = 0
        let mut i = 0
        while i < 100000:
            total = total + len(to_str([i, i + 1]))
            i = i + 1
        return total
    let fut = spawn_value(churn)
    cancel(fut)
    block_on(fut)
|pia}
                          in
                          match
                            Pia.build_source ~source_name
                              ~contents:par_cancel_source
                              ~options:snippet_options ()
                          with
                          | Error diagnostics ->
                              check "parallel cancel builds" false;
                              prerr_endline (Diagnostic.render_all diagnostics)
                          | Ok artifact -> (
                              let status =
                                Sys.command
                                  ("timeout 60 " ^ Filename.quote artifact
                                 ^ " > /dev/null 2>&1")
                              in
                              check "parallel cancel exits cleanly" (status = 0);
                              Sys.remove artifact;
                              let spin_source =
                                {pia|from std_io import print


def main() -> unit:
    let spin = fn() -> int:
        let mut n = 0
        while true:
            n = n + 1
        return n
    let fut = spawn_value(spin)
    cancel(fut)
    block_on(fut)
    print("cancelled-ok")
|pia}
                              in
                              match
                                Pia.build_source ~source_name
                                  ~contents:spin_source ~options:snippet_options
                                  ()
                              with
                              | Error diagnostics ->
                                  check "spin cancel builds" false;
                                  prerr_endline
                                    (Diagnostic.render_all diagnostics)
                              | Ok artifact -> (
                                  let run_spin env_prefix name =
                                    let log_path =
                                      artifact ^ "." ^ name ^ ".log"
                                    in
                                    let status =
                                      Sys.command
                                        (env_prefix ^ "timeout 60 "
                                       ^ Filename.quote artifact ^ " > "
                                       ^ Filename.quote log_path ^ " 2>&1")
                                    in
                                    let output =
                                      let channel = open_in_bin log_path in
                                      Fun.protect
                                        ~finally:(fun () ->
                                          close_in_noerr channel)
                                        (fun () ->
                                          really_input_string channel
                                            (in_channel_length channel))
                                    in
                                    check_string
                                      ("spin cancel output (" ^ name ^ ")")
                                      (String.concat "\n" [ "cancelled-ok"; "" ])
                                      output;
                                    check
                                      ("spin cancel run (" ^ name ^ ")")
                                      (status = 0);
                                    if status <> 0 then prerr_endline output
                                  in
                                  run_spin "" "parallel";
                                  run_spin "PIA_COOPERATIVE=1 " "cooperative";
                                  Sys.remove artifact;
                                  let rec_source =
                                    {pia|from std_io import print


def spin(n: int) -> int:
    return spin(n + 1)

def main() -> unit:
    let fut = spawn_value(fn() -> int: return spin(0))
    cancel(fut)
    block_on(fut)
    print("cancelled-ok")
|pia}
                                  in
                                  match
                                    Pia.build_source ~source_name
                                      ~contents:rec_source
                                      ~options:snippet_options ()
                                  with
                                  | Error diagnostics ->
                                      check "recursive spin cancel builds" false;
                                      prerr_endline
                                        (Diagnostic.render_all diagnostics)
                                  | Ok artifact -> (
                                      let run_rec env_prefix name =
                                        let log_path =
                                          artifact ^ "." ^ name ^ ".log"
                                        in
                                        let status =
                                          Sys.command
                                            (env_prefix ^ "timeout 60 "
                                           ^ Filename.quote artifact ^ " > "
                                           ^ Filename.quote log_path ^ " 2>&1")
                                        in
                                        let output =
                                          let channel = open_in_bin log_path in
                                          Fun.protect
                                            ~finally:(fun () ->
                                              close_in_noerr channel)
                                            (fun () ->
                                              really_input_string channel
                                                (in_channel_length channel))
                                        in
                                        check_string
                                          ("recursive spin cancel output ("
                                         ^ name ^ ")")
                                          (String.concat "\n"
                                             [ "cancelled-ok"; "" ])
                                          output;
                                        check
                                          ("recursive spin cancel run (" ^ name
                                         ^ ")")
                                          (status = 0);
                                        if status <> 0 then prerr_endline output
                                      in
                                      run_rec "" "parallel";
                                      run_rec "PIA_COOPERATIVE=1 " "cooperative";
                                      Sys.remove artifact;
                                      let preempt_source =
                                        {pia|#[privileges(ffi.native, stdio.print)]
from std_io import print

#[extern(pia_spin_forever)]
extern def spin_forever() -> int

def main() -> unit:
    let work = fn() -> int:
        with unsafe: Unsafe:
            return spin_forever()
    let fut = spawn_value(work)
    cancel(fut)
    block_on(fut)
    print("preempted-ok")
|pia}
                                      in
                                      match
                                        Pia.build_source ~source_name
                                          ~contents:preempt_source
                                          ~options:snippet_options ()
                                      with
                                      | Error diagnostics ->
                                          check "preemptive spin cancel builds"
                                            false;
                                          prerr_endline
                                            (Diagnostic.render_all diagnostics)
                                      | Ok artifact -> (
                                          let run_preempt env_prefix name =
                                            let log_path =
                                              artifact ^ "." ^ name ^ ".log"
                                            in
                                            let status =
                                              Sys.command
                                                (env_prefix ^ "timeout 60 "
                                               ^ Filename.quote artifact ^ " > "
                                               ^ Filename.quote log_path
                                               ^ " 2>&1")
                                            in
                                            let output =
                                              let channel =
                                                open_in_bin log_path
                                              in
                                              Fun.protect
                                                ~finally:(fun () ->
                                                  close_in_noerr channel)
                                                (fun () ->
                                                  really_input_string channel
                                                    (in_channel_length channel))
                                            in
                                            check_string
                                              ("preemptive spin cancel output ("
                                             ^ name ^ ")")
                                              (String.concat "\n"
                                                 [ "preempted-ok"; "" ])
                                              output;
                                            check
                                              ("preemptive spin cancel run ("
                                             ^ name ^ ")")
                                              (status = 0);
                                            if status <> 0 then
                                              prerr_endline output
                                          in
                                          run_preempt "" "parallel";
                                          run_preempt "PIA_COOPERATIVE=1 "
                                            "cooperative";
                                          Sys.remove artifact;
                                          let snapshot_source =
                                            {pia|#[privileges(ffi.native, stdio.print)]
from std_io import print

#[extern(pia_spin_forever)]
extern def spin_forever() -> int

def main() -> unit:
    let work = fn() -> int:
        with unsafe: Unsafe:
            return spin_forever()
    let fut = spawn_value(work)
    let churn = fn() -> int:
        let mut total = 0
        let mut i = 0
        while i < 6000:
            let text = to_str(i) + ":" + to_str([i, i + 1, i + 2]) + to_str(i * 7)
            total = total + len(text)
            i = i + 1
        return total
    print(churn() > 0)
    print(churn() > 0)
    cancel(fut)
    block_on(fut)
    print("snapshot-ok")
|pia}
                                          in
                                          match
                                            Pia.build_source ~source_name
                                              ~contents:snapshot_source
                                              ~options:snippet_options ()
                                          with
                                          | Error diagnostics ->
                                              check "signal snapshot builds"
                                                false;
                                              prerr_endline
                                                (Diagnostic.render_all
                                                   diagnostics)
                                          | Ok artifact -> (
                                              let run_snapshot env_prefix name =
                                                let log_path =
                                                  artifact ^ "." ^ name ^ ".log"
                                                in
                                                let status =
                                                  Sys.command
                                                    (env_prefix ^ "timeout 60 "
                                                   ^ Filename.quote artifact
                                                   ^ " > "
                                                   ^ Filename.quote log_path
                                                   ^ " 2>&1")
                                                in
                                                let output =
                                                  let channel =
                                                    open_in_bin log_path
                                                  in
                                                  Fun.protect
                                                    ~finally:(fun () ->
                                                      close_in_noerr channel)
                                                    (fun () ->
                                                      really_input_string
                                                        channel
                                                        (in_channel_length
                                                           channel))
                                                in
                                                check_string
                                                  ("signal snapshot output ("
                                                 ^ name ^ ")")
                                                  (String.concat "\n"
                                                     [
                                                       "true";
                                                       "true";
                                                       "snapshot-ok";
                                                       "";
                                                     ])
                                                  output;
                                                check
                                                  ("signal snapshot run ("
                                                 ^ name ^ ")")
                                                  (status = 0);
                                                if status <> 0 then
                                                  prerr_endline output
                                              in
                                              run_snapshot "" "parallel";
                                              run_snapshot "PIA_COOPERATIVE=1 "
                                                "cooperative";
                                              Sys.remove artifact;
                                              let sel_source =
                                                {pia|from std_io import print


def main() -> unit:
    let ch: channel[int] = channel()
    let send_work = fn() -> unit:
        send(ch, 41)
    let producer = spawn(send_work)
    select:
        case v = recv(ch):
            print(v + 1)
    block_on(producer)
    let fut = spawn_value(fn() -> int: 7)
    select:
        case v = await(fut):
            print(v)
    let empty_ch: channel[int] = channel()
    select:
        case v = recv(empty_ch):
            print(v)
        case default:
            print("empty-default")
|pia}
                                              in
                                              match
                                                Pia.build_source ~source_name
                                                  ~contents:sel_source
                                                  ~options:snippet_options ()
                                              with
                                              | Error diagnostics ->
                                                  check "select builds" false;
                                                  prerr_endline
                                                    (Diagnostic.render_all
                                                       diagnostics)
                                              | Ok artifact -> (
                                                  let run_sel env_prefix name =
                                                    let log_path =
                                                      artifact ^ "." ^ name
                                                      ^ ".log"
                                                    in
                                                    let status =
                                                      Sys.command
                                                        (env_prefix
                                                       ^ "timeout 60 "
                                                       ^ Filename.quote artifact
                                                       ^ " > "
                                                       ^ Filename.quote log_path
                                                       ^ " 2>&1")
                                                    in
                                                    let output =
                                                      let channel =
                                                        open_in_bin log_path
                                                      in
                                                      Fun.protect
                                                        ~finally:(fun () ->
                                                          close_in_noerr channel)
                                                        (fun () ->
                                                          really_input_string
                                                            channel
                                                            (in_channel_length
                                                               channel))
                                                    in
                                                    check_string
                                                      ("select output (" ^ name
                                                     ^ ")")
                                                      (String.concat "\n"
                                                         [
                                                           "42";
                                                           "7";
                                                           "empty-default";
                                                           "";
                                                         ])
                                                      output;
                                                    check
                                                      ("select run (" ^ name
                                                     ^ ")")
                                                      (status = 0);
                                                    if status <> 0 then
                                                      prerr_endline output
                                                  in
                                                  run_sel "" "parallel";
                                                  run_sel "PIA_COOPERATIVE=1 "
                                                    "cooperative";
                                                  Sys.remove artifact;
                                                  let press_source =
                                                    {pia|from std_io import print


def main() -> unit:
    let churn = fn() -> int:
        let mut total = 0
        let mut i = 0
        while i < 3000:
            let text = to_str(i) + ":" + to_str(i * 7) + to_str([i, i + 1, i + 2])
            total = total + len(text)
            i = i + 1
        return total
    let a = spawn_value(churn)
    let b = spawn_value(churn)
    let mut main_total = 0
    let mut j = 0
    while j < 3000:
        let text = to_str(j) + to_str([j])
        main_total = main_total + len(text)
        j = j + 1
    print(await(a) + await(b) + main_total > 0)
    print(await(a) == await(b))
|pia}
                                                  in
                                                  match
                                                    Pia.build_source
                                                      ~source_name
                                                      ~contents:press_source
                                                      ~options:snippet_options
                                                      ()
                                                  with
                                                  | Error diagnostics ->
                                                      check "gc pressure builds"
                                                        false;
                                                      prerr_endline
                                                        (Diagnostic.render_all
                                                           diagnostics)
                                                  | Ok artifact -> (
                                                      let log_path =
                                                        artifact ^ ".test.log"
                                                      in
                                                      let status =
                                                        Sys.command
                                                          ("timeout 60 "
                                                         ^ Filename.quote
                                                             artifact ^ " > "
                                                         ^ Filename.quote
                                                             log_path ^ " 2>&1"
                                                          )
                                                      in
                                                      let output =
                                                        let channel =
                                                          open_in_bin log_path
                                                        in
                                                        Fun.protect
                                                          ~finally:(fun () ->
                                                            close_in_noerr
                                                              channel)
                                                          (fun () ->
                                                            really_input_string
                                                              channel
                                                              (in_channel_length
                                                                 channel))
                                                      in
                                                      check_string
                                                        "gc pressure output"
                                                        (String.concat "\n"
                                                           [
                                                             "true"; "true"; "";
                                                           ])
                                                        output;
                                                      check "gc pressure run"
                                                        (status = 0);
                                                      if status <> 0 then
                                                        prerr_endline output;
                                                      Sys.remove artifact;
                                                      let blk_source =
                                                        {pia|from std_io import print


def main() -> unit:
    let ch: channel[int] = channel()
    let produce = fn() -> unit:
        send(ch, 10)
        send(ch, 20)
        send(ch, 12)
        close(ch)
    let producer = spawn(produce)
    let mut sum = 0
    let mut received = true
    while received:
        match recv_blocking(ch):
            case Some(v):
                sum = sum + v
            case None:
                received = false
    print(sum)
    block_on(producer)
|pia}
                                                      in
                                                      match
                                                        Pia.build_source
                                                          ~source_name
                                                          ~contents:blk_source
                                                          ~options:
                                                            snippet_options ()
                                                      with
                                                      | Error diagnostics ->
                                                          check
                                                            "blocking recv \
                                                             builds"
                                                            false;
                                                          prerr_endline
                                                            (Diagnostic
                                                             .render_all
                                                               diagnostics)
                                                      | Ok artifact -> (
                                                          let run_blk env_prefix
                                                              name =
                                                            let log_path =
                                                              artifact ^ "."
                                                              ^ name ^ ".log"
                                                            in
                                                            let status =
                                                              Sys.command
                                                                (env_prefix
                                                               ^ "timeout 60 "
                                                               ^ Filename.quote
                                                                   artifact
                                                               ^ " > "
                                                               ^ Filename.quote
                                                                   log_path
                                                               ^ " 2>&1")
                                                            in
                                                            let output =
                                                              let channel =
                                                                open_in_bin
                                                                  log_path
                                                              in
                                                              Fun.protect
                                                                ~finally:(fun
                                                                    () ->
                                                                  close_in_noerr
                                                                    channel)
                                                                (fun () ->
                                                                  really_input_string
                                                                    channel
                                                                    (in_channel_length
                                                                       channel))
                                                            in
                                                            check_string
                                                              ("blocking recv \
                                                                output (" ^ name
                                                             ^ ")")
                                                              (String.concat
                                                                 "\n"
                                                                 [ "42"; "" ])
                                                              output;
                                                            check
                                                              ("blocking recv \
                                                                run (" ^ name
                                                             ^ ")")
                                                              (status = 0);
                                                            if status <> 0 then
                                                              prerr_endline
                                                                output
                                                          in
                                                          run_blk "" "parallel";
                                                          run_blk
                                                            "PIA_COOPERATIVE=1 "
                                                            "cooperative";
                                                          Sys.remove artifact;
                                                          let closed_source =
                                                            {pia|
def main() -> unit:
    let ch: channel[int] = channel()
    close(ch)
    send(ch, 1)
|pia}
                                                          in
                                                          match
                                                            Pia.build_source
                                                              ~source_name
                                                              ~contents:
                                                                closed_source
                                                              ~options:
                                                                snippet_options
                                                              ()
                                                          with
                                                          | Error diagnostics ->
                                                              check
                                                                "send on \
                                                                 closed \
                                                                 channel \
                                                                 builds then \
                                                                 fails"
                                                                false;
                                                              prerr_endline
                                                                (Diagnostic
                                                                 .render_all
                                                                   diagnostics)
                                                          | Ok artifact -> (
                                                              let status =
                                                                Sys.command
                                                                  ("timeout 60 "
                                                                 ^ Filename
                                                                   .quote
                                                                     artifact
                                                                 ^ " > \
                                                                    /dev/null \
                                                                    2>&1")
                                                              in
                                                              check
                                                                "send on \
                                                                 closed \
                                                                 channel fails \
                                                                 at runtime"
                                                                (status <> 0);
                                                              Sys.remove
                                                                artifact;
                                                              let dead_source =
                                                                {pia|
def main() -> unit:
    let ch: channel[int] = channel()
    let _ = recv_blocking(ch)
|pia}
                                                              in
                                                              match
                                                                Pia.build_source
                                                                  ~source_name
                                                                  ~contents:
                                                                    dead_source
                                                                  ~options:
                                                                    snippet_options
                                                                  ()
                                                              with
                                                              | Error
                                                                  diagnostics ->
                                                                  check
                                                                    "cooperative \
                                                                     deadlock \
                                                                     builds \
                                                                     then \
                                                                     fails"
                                                                    false;
                                                                  prerr_endline
                                                                    (Diagnostic
                                                                     .render_all
                                                                       diagnostics)
                                                              | Ok artifact ->
                                                                  let status =
                                                                    Sys.command
                                                                      ("PIA_COOPERATIVE=1 \
                                                                        timeout \
                                                                        60 "
                                                                     ^ Filename
                                                                       .quote
                                                                         artifact
                                                                     ^ " > \
                                                                        /dev/null \
                                                                        2>&1")
                                                                  in
                                                                  check
                                                                    "cooperative \
                                                                     recv \
                                                                     deadlock \
                                                                     fails at \
                                                                     runtime"
                                                                    (status <> 0);
                                                                  Sys.remove
                                                                    artifact))))
                                              )))))))))))

let () =
  Harness.finish
    [
      test_core_language;
      test_conditional_expression;
      test_declassify_named_arguments;
      test_language_extensions;
      test_named_payload_matching;
      test_first_class_functions;
      test_string_builtins;
      test_type_aliases;
      test_index_assignment;
      test_full_or_patterns;
      test_recursive_exhaustiveness;
      test_rest_patterns;
      test_nested_field_assignment;
      test_opaque;
      test_generic_exceptions;
      test_try_exceptions;
      test_errdefer;
      test_finally;
      test_redundant_cases;
      test_full_pattern_exhaustiveness;
      test_generic_closures;
      test_list_comprehensions;
      test_derived_types;
      test_native_collections;
      test_fn_mut_params;
      test_unsafe_ffi;
      test_linear_types;
      test_serialization;
      test_async_spawn_slice;
      test_bare_assert_statement;
      test_multi_error_recovery;
      test_diagnostic_spans;
      test_frontend_robustness;
      test_literal_synthetic_fill;
      test_synthetic_callee_from_registry;
      test_qualified_registry_fill;
      test_variable_types_from_env;
      test_deterministic_types_synthetic_fill;
      test_list_tuple_types_from_children;
      test_call_arguments_from_filled_children;
      test_generic_indirect_callee_fill;
      test_composite_types_from_children;
      test_field_constructor_types_from_children;
      test_call_match_try_closure_types_from_children;
    ]
