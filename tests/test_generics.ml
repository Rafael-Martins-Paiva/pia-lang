module Diagnostic = Pia.Diagnostic
module Source_file = Pia.Source_file
module Span = Pia.Span
open Harness

let snippet_options =
  { Pia.Driver.default_options with Pia__Check_session.strict = false }

let test_checked_integer_arithmetic () =
  let directory = Filename.temp_file "pia-checked-int" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "checked_int.pia" in
  let log_path = source_name ^ ".test.log" in
  let run_source name source =
    let source_path = Filename.concat directory name in
    let artifact_path =
      match Filename.chop_suffix_opt ~suffix:".pia" source_path with
      | Some base -> base ^ ".exe"
      | None -> source_path ^ ".exe"
    in
    let source_channel = open_out_bin source_path in
    Fun.protect
      ~finally:(fun () -> close_out_noerr source_channel)
      (fun () -> output_string source_channel source);
    match
      Pia.build_source ~source_name:source_path ~contents:source
        ~options:snippet_options ()
    with
    | Error diagnostics ->
        check name false;
        prerr_endline (Diagnostic.render_all diagnostics);
        (1, "")
    | Ok artifact ->
        let output_log = artifact ^ ".test.log" in
        let status =
          Sys.command
            (Filename.quote artifact ^ " > " ^ Filename.quote output_log
           ^ " 2>&1")
        in
        let output =
          let channel = open_in_bin output_log in
          Fun.protect
            ~finally:(fun () -> close_in_noerr channel)
            (fun () -> really_input_string channel (in_channel_length channel))
        in
        let _ = artifact_path in
        let _ = log_path in
        (status, output)
  in
  let positive_status, positive_output =
    run_source "positive.pia"
      "from std_io import print\n\n\
       def main() -> unit:\n\
      \    print(1 + 2)\n\
      \    print(5 - 3)\n\
      \    print(4 * 3)\n\
      \    print(8 / 2)\n\
      \    print(8 % 3)\n\
      \    print(-1)"
  in
  check "checked integer arithmetic succeeds" (positive_status = 0);
  check_string "checked integer arithmetic output"
    (String.concat "\n" [ "3"; "2"; "12"; "4"; "2"; "-1"; "" ])
    positive_output;
  let overflow_source =
    "from std_io import print\n\n\
     def main() -> unit:\n\
    \    let value = 4611686018427387903\n\
    \    print(value * value)"
  in
  let overflow_status, overflow_output =
    run_source "overflow.pia" overflow_source
  in
  check "checked integer overflow rejected at runtime" (overflow_status <> 0);
  check "checked integer overflow diagnostic"
    (string_contains overflow_output "integer overflow");
  check "checked integer overflow has no wraparound output"
    (not (string_contains overflow_output "1\n"))

let test_int64_and_checked_conversion () =
  let directory = Filename.temp_file "pia-numeric" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let write_file path contents =
    let channel = open_out_bin path in
    Fun.protect
      ~finally:(fun () -> close_out_noerr channel)
      (fun () -> output_string channel contents)
  in
  let run_case name source =
    let case_source = Filename.concat directory (name ^ ".pia") in
    let artifact =
      match Filename.chop_suffix_opt ~suffix:".pia" case_source with
      | Some base -> base ^ ".exe"
      | None -> case_source ^ ".exe"
    in
    let case_log = artifact ^ ".test.log" in
    write_file case_source source;
    match
      Pia.build_source ~source_name:case_source ~contents:source
        ~options:snippet_options ()
    with
    | Error diagnostics ->
        check name false;
        prerr_endline (Diagnostic.render_all diagnostics);
        (1, "")
    | Ok _ ->
        let status =
          Sys.command
            (Filename.quote artifact ^ " > " ^ Filename.quote case_log ^ " 2>&1")
        in
        let output =
          let channel = open_in_bin case_log in
          Fun.protect
            ~finally:(fun () -> close_in_noerr channel)
            (fun () -> really_input_string channel (in_channel_length channel))
        in
        (status, output)
  in
  let int64_status, int64_output =
    run_case "int64"
      {pia|from std_io import print


def main() -> unit:
    let min = -9223372036854775807 - 1
    let max = 9223372036854775807
    print(min)
    print(max)
    match max:
        case 9223372036854775807:
            print("max pattern")
        case _:
            print("wrong")
    print(to_int(to_float("-9223372036854775808")))
|pia}
  in
  check "int64 literals runtime match conversion" (int64_status = 0);
  check_string "int64 literals runtime match conversion output"
    (String.concat "\n"
       [
         "-9223372036854775808";
         "9223372036854775807";
         "max pattern";
         "-9223372036854775808";
         "";
       ])
    int64_output;
  let valid_status, valid_output =
    run_case "valid_numeric"
      "from std_io import print\n\n\
       def main() -> unit:\n\
      \    print(to_int(\"+1\"))\n\
      \    print(to_int(\"-1\"))\n\
      \    print(to_float(\"1e3\"))\n\
      \    print(to_int(\"1\"))"
  in
  check "numeric conversion valid forms" (valid_status = 0);
  check "numeric conversion valid output" (valid_output = "1\n-1\n1000\n1\n");
  let invalid_sources =
    [
      ("integer_overflow", "print(to_int(\"999999999999999999999999999999\"))");
      ("integer_embedded_nul", "print(to_int(\"1\\0x\"))");
      ("integer_syntax", "print(to_int(\"1 \"))");
      ("float_embedded_nul", "print(to_float(\"1\\0x\"))");
      ("float_nan", "print(to_float(\"nan\"))");
      ("float_inf", "print(to_float(\"inf\"))");
      ("float_overflow", "print(to_float(\"1e9999\"))");
    ]
  in
  List.iter
    (fun (name, expression) ->
      let status, output =
        run_case name
          ("from std_io import print\n\ndef main() -> unit:\n    " ^ expression)
      in
      check (name ^ " rejected") (status <> 0);
      check (name ^ " diagnostic") (string_contains output "pia runtime error"))
    invalid_sources

let test_user_defined_generics () =
  check_ok
    "user-defined generic functions independent recursive nested instantiations"
    {pia|from std_io import print


def id[T](value: T) -> T:
    return value

def wrap[T](value: T) -> option[T]:
    return Some(value)

def choose[T](condition: bool, left: T, right: T) -> T:
    if condition:
        return left
    return right

def repeat[T](value: T, count: int) -> T:
    if count == 0:
        return value
    return repeat(value, count - 1)

def main() -> unit:
    let number: int = id(1)
    let text: str = id("x")
    print(number + 1)
    print(text + "y")
    print(choose(true, 1, 2))
    print(choose(false, "a", "b"))
    match wrap(4):
        case Some(value):
            print(value + 1)
        case None:
            print(0)
    print(repeat(3, 2))
    print(repeat("ok", 2))
|pia}

let test_generic_records_enums () =
  check_ok
    "mixed named positional record construction preserves order reordering \
     defaults"
    {pia|from std_io import print


record Box[T]:
    value: T
    label: str = "x"
    count: int = 1

def main() -> unit:
    let leading_positional = Box("x", label="y")
    let named_reordered = Box(label="y", value=1)
    let defaults = Box(value="x", count=3)
    print(leading_positional.value + leading_positional.label)
    print(named_reordered.value)
    print(named_reordered.label)
    print(defaults.label)
    print(defaults.count)
|pia};
  expect_error "mixed construction duplicate"
    "E_TYPE_CONSTRUCTOR_FIELD_DUPLICATE"
    "record Box:\n\
    \    value: int\n\n\
     def main()->unit:\n\
    \    let x = Box(1, value=2)\n\
    \    unit";
  expect_error "mixed construction unknown" "E_TYPE_CONSTRUCTOR_FIELD_UNKNOWN"
    "record Box:\n\
    \    value: int\n\n\
     def main()->unit:\n\
    \    let x = Box(value=1, other=2)\n\
    \    unit";
  expect_error "mixed construction named then positional"
    "E_TYPE_CONSTRUCTOR_FIELD"
    "record Box:\n\
    \    value: int\n\
    \    label: str\n\n\
     def main()->unit:\n\
    \    let x = Box(value=1, \"x\")\n\
    \    unit";
  check_ok
    "user-defined generic records enums construction matching fields inference"
    {pia|from std_io import print


record Box[T]:
    value: T
    label: str = "x"

enum Choice[T]:
    Empty
    One(T)
    Named(value: T, label: str)

def get[T](value: Box[T]) -> T:
    return value.value

def choose[T](value: Choice[T], fallback: T) -> T:
    match value:
        case Empty:
            return fallback
        case One(inner):
            return inner
        case Named(value=inner, label=_):
            return inner

def main() -> unit:
    let number_box = Box(1)
    let text_box = Box(value="x", label="y")
    let number_choice: Choice[int] = One(2)
    let named_choice = Named(value="x", label="y")
    let nested = Box(Box(4))
    print(number_box.value)
    print(text_box.value + text_box.label)
    print(get(number_box))
    print(get(text_box))
    print(choose(number_choice, 3))
    print(choose(named_choice, "z"))
    match number_choice:
        case Empty:
            print(0)
        case One(value) | Named(value=value, label=_):
            print(value + 1)
    print(nested.value.value)
    let mut mutable_box = Box(5)
    mutable_box.value = 6
    print(mutable_box.value)
|pia};
  check_ok
    "generic records enums nested shared patterns named payload recursive"
    {pia|from std_io import print


record Pair[A, B]:
    left: A
    right: B

enum Tree[T]:
    Leaf
    Node(value: T, left: Tree[T], right: Tree[T])

def main() -> unit:
    let pair = Pair(1, "x")
    let tree = Node(value=1, left=Leaf, right=Node(value=2, left=Leaf, right=Leaf))
    match pair:
        case Pair(left=left | left, right="x" | "y"):
            print(left)
        case Pair(left=_, right=_):
            print(0)
    match tree:
        case Leaf:
            print(0)
        case Node(value=value, left=Leaf | Node(value=_, left=_, right=_), right=_):
            print(value)
|pia};
  expect_error "generic record duplicate type param" "E_TYPE_PARAM"
    "record Box[T, T]:\n    value: T";
  expect_error "generic enum duplicate type param" "E_TYPE_PARAM"
    "enum Box[T, T]:\n    Value(T)";
  expect_error "generic record unknown type param" "E_TYPE_UNKNOWN"
    "record Box[T]:\n    value: U";
  expect_error "generic enum unknown type param" "E_TYPE_UNKNOWN"
    "enum Box[T]:\n    Value(U)";
  expect_error "generic type arity" "E_TYPE_ARITY"
    "record Box[T]:\n\
    \    value: T\n\n\
     def main() -> unit:\n\
    \    let x: Box[int, str] = Box(1)\n\
    \    unit";
  expect_error "generic type missing args" "E_TYPE_ARITY"
    "record Box[T]:\n\
    \    value: T\n\n\
     def main() -> unit:\n\
    \    let x: Box = Box(1)\n\
    \    unit";
  expect_error "generic construction conflict" "E_TYPE_MISMATCH"
    "record Box[T]:\n\
    \    value: T\n\n\
     def main() -> unit:\n\
    \    let x: Box[int] = Box(\"x\")\n\
    \    unit";
  expect_error "generic construction conflict" "E_TYPE_MISMATCH"
    "from std_io import print\n\n\
     enum Box[T]:\n\
    \    One(T)\n\
    \    Two(T)\n\n\
     def main() -> unit:\n\
    \    match One(1):\n\
    \        case One(value):\n\
    \            unit\n\
    \        case Two(value):\n\
    \            print(value + \"x\")";
  expect_error "generic matching conflict" "E_TYPE_MISMATCH"
    "from std_io import print\n\n\
     enum Box[T]:\n\
    \    One(T)\n\n\
     def main() -> unit:\n\
    \    match One(1):\n\
    \        case One(value):\n\
    \            print(value + \"x\")";
  expect_error "generic named payload duplicate"
    "E_MATCH_PATTERN_FIELD_DUPLICATE"
    "enum Box[T]:\n\
    \    Named(value: T, label: str)\n\n\
     def main() -> unit:\n\
    \    match Named(value=1, label=\"x\"):\n\
    \        case Named(value=x, value=y, label=_):\n\
    \            unit";
  expect_error "generic named payload unknown" "E_MATCH_PATTERN_FIELD"
    "record Box[T]:\n\
    \    value: T\n\n\
     def main() -> unit:\n\
    \    match Box(1):\n\
    \        case Box(other=_):\n\
    \            unit";
  expect_error "generic non-exhaustive" "E_MATCH_NON_EXHAUSTIVE"
    "enum Box[T]:\n\
    \    Empty\n\
    \    One(T)\n\n\
     def main() -> unit:\n\
    \    match Empty:\n\
    \        case Empty:\n\
    \            unit";
  expect_error "generic record field type" "E_TYPE_MISMATCH"
    "from std_io import print\n\n\
     record Box[T]:\n\
    \    value: T\n\n\
     def main() -> unit:\n\
    \    let x = Box(1)\n\
    \    print(x.value + \"x\")";
  expect_error "generic record field unknown" "E_TYPE_FIELD_UNKNOWN"
    "from std_io import print\n\n\
     record Box[T]:\n\
    \    value: T\n\n\
     def main() -> unit:\n\
    \    let x = Box(1)\n\
    \    print(x.other)"

let test_user_defined_generic_c_backend () =
  let directory = Filename.temp_file "pia-generic" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "generic.pia" in
  let log_path = source_name ^ ".test.log" in
  let source =
    {pia|from std_io import print


record Box:
    value: int

def id[T](value: T) -> T:
    return value

def choose[T](condition: bool, left: T, right: T) -> T:
    if condition:
        return left
    return right

def main() -> unit:
    print(id(1))
    print(id("x"))
    print(id(1.5))
    print(id([1, 2]))
    print(id((1, "x")))
    print(id(Box(value=3)))
    print(id(Some(4)))
    print(choose(true, 1, 2))
    print(choose(false, "a", "b"))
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
      check "generic C backend builds" false;
      prerr_endline (Diagnostic.render_all diagnostics)
  | Ok artifact ->
      let output_log = artifact ^ ".test.log" in
      let status =
        Sys.command
          (Filename.quote artifact ^ " > " ^ Filename.quote output_log ^ " 2>&1")
      in
      let output =
        let channel = open_in_bin output_log in
        Fun.protect
          ~finally:(fun () -> close_in_noerr channel)
          (fun () -> really_input_string channel (in_channel_length channel))
      in
      let _ = log_path in
      check "generic C backend builds" true;
      check "generic C backend runs" (status = 0);
      check_string "generic C backend output"
        (String.concat "\n"
           [
             "1";
             "x";
             "1.5";
             "[1, 2]";
             "(1, x)";
             "Box(value=3)";
             "Some(4)";
             "1";
             "b";
             "";
           ])
        output

let test_user_defined_generic_contract () =
  match
    Pia.contract_source ~source_name:"test.pia"
      ~contents:
        {pia|
#[expose(id, wrap)]
def id[T](value: T) -> T:
    return value
def wrap[T](value: T) -> option[T]:
    return Some(value)
|pia}
      ~options:snippet_options ()
  with
  | Ok rendered ->
      check "generic contract type params rendering"
        (string_contains rendered "\"name\":\"id\""
        && string_contains rendered "\"type_signature\":\"(T) -> T\""
        && string_contains rendered "\"type_params\":[\"T\"]"
        && string_contains rendered
             "\"name\":\"value\",\"type\":{\"kind\":\"var\",\"name\":\"T\"}"
        && string_contains rendered "\"type_signature\":\"(T) -> option[T]\"")
  | Error diagnostics ->
      check "generic contract type params rendering" false;
      prerr_endline (Diagnostic.render_all diagnostics)

let test_generic_record_enum_c_backend () =
  let directory = Filename.temp_file "pia-generic-types" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "generic_types.pia" in
  let source =
    {pia|from std_io import print


record Box[T]:
    value: T

enum Choice[T]:
    Empty
    One(T)
    Named(value: T, label: str)

def main() -> unit:
    let number = Box(1)
    let text = Box("x")
    print(number.value + 1)
    print(text.value)
    match One(2):
        case Empty:
            print(0)
        case One(value):
            print(value + number.value)
        case Named(value=value, label=_):
            print(value)
    match Named(value=3, label="x"):
        case Empty:
            print(0)
        case One(value):
            print(value)
        case Named(value=value, label=label):
            print(to_str(value) + label)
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
      check "generic record enum C backend builds" false;
      prerr_endline (Diagnostic.render_all diagnostics)
  | Ok artifact ->
      let output_log = artifact ^ ".test.log" in
      let status =
        Sys.command
          (Filename.quote artifact ^ " > " ^ Filename.quote output_log ^ " 2>&1")
      in
      let output =
        let channel = open_in_bin output_log in
        Fun.protect
          ~finally:(fun () -> close_in_noerr channel)
          (fun () -> really_input_string channel (in_channel_length channel))
      in
      check "generic record enum C backend builds" true;
      check "generic record enum C backend runs" (status = 0);
      check_string "generic record enum C backend output"
        (String.concat "\n" [ "2"; "x"; "3"; "3x"; "" ])
        output

let test_generic_record_enum_contract () =
  let source =
    {pia|
#[expose(Box, Choice)]
record Box[T]:
    value: T

enum Choice[T]:
    Empty
    One(T)
    Named(value: T, label: str)
|pia}
  in
  let render () =
    Pia.contract_source ~source_name:"test.pia" ~contents:source
      ~options:snippet_options ()
  in
  match render () with
  | Ok rendered -> (
      check "generic record enum contract type params fields constructors"
        (string_contains rendered "\"name\":\"Box\""
        && string_contains rendered "\"type_signature\":\"Box[T]\""
        && string_contains rendered "\"type_params\":[\"T\"]"
        && string_contains rendered
             "\"name\":\"value\",\"type\":{\"kind\":\"var\",\"name\":\"T\"}"
        && string_contains rendered "\"name\":\"Choice\""
        && string_contains rendered "\"type_signature\":\"Choice[T]\""
        && string_contains rendered
             "\"name\":\"One\",\"params\":[{\"name\":\"arg0\",\"type\":{\"kind\":\"var\",\"name\":\"T\"}}]"
        && string_contains rendered
             "\"name\":\"Named\",\"params\":[{\"name\":\"value\",\"type\":{\"kind\":\"var\",\"name\":\"T\"}},{\"name\":\"label\",\"type\":{\"kind\":\"str\"}}]"
        );
      match render () with
      | Ok again ->
          check "generic record enum contract reproducible" (again = rendered)
      | Error _ -> check "generic record enum contract reproducible" false)
  | Error diagnostics ->
      check "generic record enum contract type params fields constructors" false;
      prerr_endline (Diagnostic.render_all diagnostics)

let test_where_clauses () =
  check_ok "where clauses register propagate infer checked constraints"
    {pia|from std_io import print


def ordered[T](left: T, right: T) -> T where T: Ordered:
    return left if left < right else right

def equal[T](left: T, right: T) -> bool where T: Eq:
    return left == right

def add[T](left: T, right: T) -> T where T: Num:
    return left + right

def render[T](value: T) -> str where T: Show:
    return to_str(value)

def duplicate[T](value: T) -> T where T: Clone:
    return clone(value)

def render_if_same[T](left: T, right: T) -> str where T: Eq, T: Show:
    return to_str(left) if left == right else to_str(right)

def caller[T](left: T, right: T) -> str where T: Eq, T: Show:
    return render_if_same(left, right)

def mixed[T, U](value: T, other: U) -> T where T: Clone, U: Show:
    let rendered = to_str(other)
    return clone(value)

def main() -> unit:
    print(ordered(1, 2))
    print(ordered("x", "y"))
    print(equal(1, 1))
    print(equal("x", "y"))
    print(add(1, 2))
    print(add(1.5, 2.5))
    print(render(1))
    print(render("x"))
    print(duplicate(1))
    print(duplicate("x"))
    print(render_if_same(1, 1))
    print(render_if_same("x", "y"))
    print(caller(1, 1))
    print(caller("x", "x"))
    print(mixed(1, "x"))
|pia};
  check_ok "where clauses can extend inline constraints without conflict"
    "from std_io import print\n\n\
     def id[T: Ordered](a: T, b: T) -> T where T: Eq:\n\
    \    return a if a < b and a == b else b\n\n\
     def main()->unit:\n\
    \    print(id(1, 1))";
  expect_error "where rejects concrete type conflict" "E_TYPE_MISMATCH"
    "from std_io import print\n\n\
     def equal[T](a: T, b: T) -> bool where T: Eq:\n\
    \    return a == b\n\n\
     def main()->unit:\n\
    \    print(equal(1, \"x\"))";
  expect_error "where rejects concrete invalid type" "E_TYPE_CONSTRAINT"
    "from std_io import print\n\n\
     def equal[T](a: T, b: T) -> bool where T: Eq:\n\
    \    return a == b\n\n\
     def main()->unit:\n\
    \    let f = fn(a: int): a\n\
    \    print(equal(f, f))";
  expect_error "where rejects type argument conflict" "E_TYPE_MISMATCH"
    "from std_io import print\n\n\
     def render_if_same[T](a: T, b: T) -> str where T: Eq, T: Show:\n\
    \    return to_str(a) if a == b else to_str(b)\n\n\
     def main()->unit:\n\
    \    print(render_if_same(1, \"x\"))";
  expect_error "where rejects ordered invalid concrete" "E_TYPE_CONSTRAINT"
    "from std_io import print\n\n\
     def min[T](a: T, b: T) -> T where T: Ordered:\n\
    \    return a if a < b else b\n\n\
     def main()->unit:\n\
    \    print(min(unit, unit))";
  expect_error "where rejects num invalid concrete" "E_TYPE_CONSTRAINT"
    "from std_io import print\n\n\
     def add[T](a: T, b: T) -> T where T: Num:\n\
    \    return a + b\n\n\
     def main()->unit:\n\
    \    print(add(\"x\", \"y\"))";
  expect_error "where rejects show invalid concrete" "E_TYPE_CONSTRAINT"
    "from std_io import print\n\n\
     def render[T](value: T) -> str where T: Show:\n\
    \    return to_str(value)\n\n\
     def main()->unit:\n\
    \    let f = fn(a: int): a\n\
    \    print(render(f))";
  expect_error "where rejects clone invalid concrete" "E_TYPE_CONSTRAINT"
    "from std_io import print\n\n\
     def duplicate[T](value: T) -> T where T: Clone:\n\
    \    return clone(value)\n\n\
     def main()->unit:\n\
    \    let f = fn(a: int): a\n\
    \    print(duplicate(f))";
  expect_error "where rejects caller missing bound" "E_TYPE_CONSTRAINT"
    "def equal[T](a: T, b: T) -> bool where T: Eq:\n\
    \    return a == b\n\
     def caller[T](a: T, b: T) -> bool:\n\
    \    return equal(a, b)";
  expect_error "where rejects caller wrong bound" "E_TYPE_CONSTRAINT"
    "def equal[T](a: T, b: T) -> bool where T: Eq:\n\
    \    return a == b\n\
     def caller[T](a: T, b: T) -> bool where T: Show:\n\
    \    return equal(a, b)";
  check_ok "where caller propagation accepted separately checked above"
    "from std_io import print\n\n\
     def equal[T](a: T, b: T) -> bool where T: Eq:\n\
    \    return a == b\n\
     def caller[T](a: T, b: T) -> bool where T: Eq:\n\
    \    return equal(a, b)\n\
     def main()->unit:\n\
    \    print(caller(1, 1))";
  expect_error "where rejects unknown type parameter" "E_TYPE_CONSTRAINT"
    "def id[T](a: T) -> T where U: Eq:\n    return a";
  expect_error "where rejects unknown constraint" "E_TYPE_CONSTRAINT"
    "def id[T](a: T) -> T where T: Equal:\n    return a";
  expect_error "where rejects duplicate type parameter" "E_TYPE_PARAM"
    "def id[T, T](a: T) -> T where T: Eq:\n    return a";
  expect_error "where rejects duplicate constraint" "E_TYPE_CONSTRAINT"
    "def id[T](a: T) -> T where T: Eq, T: Eq:\n    return a";
  expect_error "where rejects inline and where duplicate" "E_TYPE_CONSTRAINT"
    "def id[T: Eq](a: T) -> T where T: Eq:\n    return a";
  expect_error "where rejects arity conflict" "E_TYPE_ARITY"
    "from std_io import print\n\n\
     def equal[T](a: T, b: T) -> bool where T: Eq:\n\
    \    return a == b\n\n\
     def main()->unit:\n\
    \    print(equal(1, 1, 1))";
  let contract_contents =
    {pia|
#[expose(everything)]
def everything[T](a: T, b: T) -> T where T: Ordered, T: Eq, T: Num, T: Show, T: Clone:
    return clone(a)
|pia}
  in
  let render_contract () =
    Pia.contract_source ~source_name:"test.pia" ~contents:contract_contents
      ~options:snippet_options ()
  in
  match render_contract () with
  | Ok rendered -> (
      check "where contract type_param_constraints all checked kinds"
        (string_contains rendered
           "\"name\":\"T\",\"constraints\":[\"Ordered\",\"Eq\",\"Num\",\"Show\",\"Clone\"]");
      check "where contract retains type_params"
        (string_contains rendered "\"type_params\":[\"T\"]");
      match render_contract () with
      | Ok again -> check "where contract reproducible" (again = rendered)
      | Error diagnostics ->
          check "where contract reproducible" false;
          prerr_endline (Diagnostic.render_all diagnostics))
  | Error diagnostics ->
      check "where contract type_param_constraints all checked kinds" false;
      prerr_endline (Diagnostic.render_all diagnostics)

let test_where_c_backend () =
  let directory = Filename.temp_file "pia-where" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "where.pia" in
  let source =
    {pia|from std_io import print


def ordered[T](left: T, right: T) -> T where T: Ordered:
    return left if left < right else right

def equal[T](left: T, right: T) -> bool where T: Eq:
    return left == right

def add[T](left: T, right: T) -> T where T: Num:
    return left + right

def render[T](value: T) -> str where T: Show:
    return to_str(value)

def duplicate[T](value: T) -> T where T: Clone:
    return clone(value)

def caller[T](left: T, right: T) -> str where T: Eq, T: Show:
    return render(left) if left == right else render(right)

def main() -> unit:
    print(ordered(1, 2))
    print(ordered("x", "y"))
    print(equal(1, 1))
    print(equal("x", "y"))
    print(add(1, 2))
    print(add(1.5, 2.5))
    print(render(1))
    print(render("x"))
    print(duplicate([1, 2]))
    print(caller(1, 1))
    print(caller("x", "x"))
|pia}
  in
  match
    Pia.build_source ~source_name ~contents:source ~options:snippet_options ()
  with
  | Error diagnostics ->
      check "where C backend builds" false;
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
      check "where C backend builds" true;
      check "where C backend runs" (status = 0);
      check_string "where C backend output"
        (String.concat "\n"
           [
             "1";
             "x";
             "true";
             "false";
             "3";
             "4";
             "1";
             "x";
             "[1, 2]";
             "1";
             "x";
             "";
           ])
        output;
      if status <> 0 then prerr_endline output

let test_annotated_empty_list_in_generic_body () =
  check_ok "annotated empty list does not constrain generic parameter"
    {pia|
#[expose(f, g)]

def f[T](x: T) -> list[T]:
    let mut output: list[T] = []
    output = output + [x]
    return output

def g[T](x: T) -> list[T]:
    let output: list[T] = []
    return output
|pia};
  expect_error "generic parameter constrained to concrete type still rejected"
    "E_TYPE_MISMATCH"
    {pia|
#[expose(f)]

def f[T](x: T) -> T:
    let y: int = x
    return y
|pia};
  expect_error "generic parameter constrained to another parameter rejected"
    "E_TYPE_MISMATCH"
    {pia|
#[expose(f)]

def f[T, U](a: T, b: U) -> T:
    let x: T = b
    return x
|pia}

let () =
  Harness.finish
    [
      test_checked_integer_arithmetic;
      test_int64_and_checked_conversion;
      test_user_defined_generics;
      test_generic_records_enums;
      test_user_defined_generic_c_backend;
      test_generic_record_enum_c_backend;
      test_user_defined_generic_contract;
      test_generic_record_enum_contract;
      test_where_clauses;
      test_where_c_backend;
      test_annotated_empty_list_in_generic_body;
    ]
