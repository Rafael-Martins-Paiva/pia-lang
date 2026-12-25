module Diagnostic = Pia.Diagnostic
module Source_file = Pia.Source_file
module Span = Pia.Span
open Harness

let snippet_options =
  { Pia.Driver.default_options with Pia__Check_session.strict = false }

let test_clone_constraint () =
  check_ok
    "Clone type constraint checked cloning per-call inference concrete types \
     caller"
    {pia|from std_io import print


record Pair:
    value: int

enum Choice:
    Empty
    One(int)

def duplicate[T: Clone](value: T) -> T:
    return clone(value)

def duplicate_pair[T: Clone](left: T, right: T) -> T:
    return clone(left)

def caller[T: Clone](value: T) -> T:
    return duplicate(value)

def main() -> unit:
    print(duplicate(unit))
    print(duplicate(true))
    print(duplicate(1))
    print(duplicate(1.5))
    print(duplicate("x"))
    print(duplicate(b"x"))
    print(duplicate([1]))
    print(duplicate((1, "x")))
    print(duplicate(Some(1)))
    print(duplicate(Ok(1)))
    print(duplicate(Err("x")))
    print(duplicate(Pair(1)))
    print(duplicate(Empty))
    print(duplicate(One(1)))
    print(duplicate(1))
    print(duplicate("x"))
    print(duplicate_pair(1, 2))
    print(duplicate_pair("x", "y"))
    print(caller(1))
    print(caller("x"))
|pia};
  expect_error "Clone concrete conflict" "E_TYPE_MISMATCH"
    "from std_io import print\n\n\
     def duplicate_pair[T: Clone](left: T, right: T) -> T:\n\
    \    return clone(left)\n\n\
     def main()->unit:\n\
    \    print(duplicate_pair(1, \"x\"))";
  expect_error "Clone concrete type conflict" "E_TYPE_MISMATCH"
    "from std_io import print\n\n\
     def duplicate_pair[T: Clone](left: T, right: T) -> T:\n\
    \    return clone(left)\n\n\
     def main()->unit:\n\
    \    print(duplicate_pair(1, \"x\"))";
  expect_error "Clone required for clone on type parameter" "E_TYPE_CONSTRAINT"
    "def duplicate[T](value: T) -> T:\n    return clone(value)";
  expect_error "Clone invalid function" "E_TYPE_CONSTRAINT"
    "from std_io import print\n\n\
     def duplicate[T: Clone](value: T) -> T:\n\
    \    return clone(value)\n\n\
     def main()->unit:\n\
    \    let f = fn(a: int): a\n\
    \    print(duplicate(f))";
  expect_error "Clone invalid exception" "E_TYPE_CONSTRAINT"
    "from std_io import print\n\n\
     exception E\n\
     def duplicate[T: Clone](value: T) -> T:\n\
    \    return clone(value)\n\n\
     def main()->unit:\n\
    \    let e = E()\n\
    \    print(duplicate(e))";
  expect_error "Clone caller bound required" "E_TYPE_CONSTRAINT"
    "def duplicate[T: Clone](value: T) -> T:\n\
    \    return clone(value)\n\
     def caller[T](value: T) -> T:\n\
    \    return duplicate(value)";
  expect_error "Clone Show does not imply Clone" "E_TYPE_CONSTRAINT"
    "def duplicate[T: Clone](value: T) -> T:\n\
    \    return clone(value)\n\
     def caller[T: Show](value: T) -> T:\n\
    \    return duplicate(value)";
  expect_error "Clone Ordered does not imply Clone" "E_TYPE_CONSTRAINT"
    "def duplicate[T: Clone](value: T) -> T:\n\
    \    return clone(value)\n\
     def caller[T: Ordered](value: T) -> T:\n\
    \    return duplicate(value)";
  expect_error "Clone Eq does not imply Clone" "E_TYPE_CONSTRAINT"
    "def duplicate[T: Clone](value: T) -> T:\n\
    \    return clone(value)\n\
     def caller[T: Eq](value: T) -> T:\n\
    \    return duplicate(value)";
  expect_error "Clone Num does not imply Clone" "E_TYPE_CONSTRAINT"
    "def duplicate[T: Clone](value: T) -> T:\n\
    \    return clone(value)\n\
     def caller[T: Num](value: T) -> T:\n\
    \    return duplicate(value)";
  expect_error "Clone unknown constraint" "E_TYPE_CONSTRAINT"
    "def id[T: Copy](a: T) -> T:\n    return a";
  expect_error "Clone duplicate type parameter" "E_TYPE_PARAM"
    "def id[T: Clone, T](a: T) -> T:\n    return a";
  expect_error "Clone arity rejects extra argument" "E_TYPE_ARITY"
    "from std_io import print\n\n\
     def duplicate[T: Clone](value: T) -> T:\n\
    \    return clone(value)\n\n\
     def main()->unit:\n\
    \    print(duplicate(1, 2))";
  let contract_contents =
    {pia|
#[expose(duplicate)]
def duplicate[T: Clone](value: T) -> T:
    return clone(value)
|pia}
  in
  let render_contract () =
    Pia.contract_source ~source_name:"test.pia" ~contents:contract_contents
      ~options:snippet_options ()
  in
  match render_contract () with
  | Ok rendered -> (
      check "Clone contract type_param_constraints"
        (string_contains rendered "\"name\":\"T\",\"constraints\":[\"Clone\"]");
      match render_contract () with
      | Ok again -> check "Clone contract reproducible" (again = rendered)
      | Error diagnostics ->
          check "Clone contract reproducible" false;
          prerr_endline (Diagnostic.render_all diagnostics))
  | Error diagnostics ->
      check "Clone contract type_param_constraints" false;
      prerr_endline (Diagnostic.render_all diagnostics)

let test_clone_c_backend () =
  let directory = Filename.temp_file "pia-clone" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "clone.pia" in
  let source =
    {pia|from std_io import print


record Pair:
    value: int

enum Choice:
    Empty
    One(int)

def duplicate[T: Clone](value: T) -> T:
    return clone(value)

def main() -> unit:
    print(duplicate(unit))
    print(duplicate(true))
    print(duplicate(1))
    print(duplicate(1.5))
    print(duplicate("x"))
    print(duplicate(b"x"))
    print(duplicate([1, 2]))
    print(duplicate((1, "x")))
    print(duplicate(Some(1)))
    print(duplicate(Ok(1)))
    print(duplicate(Err("x")))
    print(duplicate(Pair(1)))
    print(duplicate(Empty))
    print(duplicate(One(1)))
    let mut original_list = [1]
    let cloned_list = clone(original_list)
    original_list[0] = 2
    print(cloned_list)
    print(original_list)
    let mut original_record = Pair(1)
    let cloned_record = clone(original_record)
    original_record.value = 2
    print(cloned_record)
    print(original_record)
    let mut inner = [1]
    let mut original_nested = [inner]
    let cloned_nested = clone(original_nested)
    inner[0] = 2
    print(cloned_nested)
    print(original_nested)
|pia}
  in
  match
    Pia.build_source ~source_name ~contents:source ~options:snippet_options ()
  with
  | Error diagnostics ->
      check "Clone C backend builds" false;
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
      check "Clone C backend builds" true;
      check "Clone C backend runs" (status = 0);
      check_string "Clone C backend output"
        (String.concat "\n"
           [
             "unit";
             "true";
             "1";
             "1.5";
             "x";
             "x";
             "[1, 2]";
             "(1, x)";
             "Some(1)";
             "Ok(1)";
             "Err(x)";
             "Pair(value=1)";
             "Empty";
             "One(1)";
             "[1]";
             "[2]";
             "Pair(value=1)";
             "Pair(value=2)";
             "[[1]]";
             "[[2]]";
             "";
           ])
        output;
      if status <> 0 then prerr_endline output

let test_show_constraint () =
  check_ok
    "Show type constraint checked to_str per-call inference concrete types \
     caller"
    {pia|from std_io import print


record Pair:
    value: int

enum Choice:
    Empty
    One(int)

def render[T: Show](value: T) -> str:
    return to_str(value)

def render_pair[T: Show](left: T, right: T) -> str:
    return to_str(left) + " " + to_str(right)

def caller[T: Show](value: T) -> str:
    return render(value)

def main() -> unit:
    print(render(unit))
    print(render(true))
    print(render(1))
    print(render(1.5))
    print(render("x"))
    print(render(b"x"))
    print(render([1]))
    print(render((1, "x")))
    print(render(Some(1)))
    print(render(Ok(1)))
    print(render(Err("x")))
    print(render(Pair(1)))
    print(render(Empty))
    print(render(One(1)))
    print(render_pair(1, 2))
    print(render_pair("x", "y"))
    print(caller(1))
    print(caller("x"))
|pia};
  expect_error "Show concrete conflict" "E_TYPE_MISMATCH"
    "from std_io import print\n\n\
     def render_pair[T: Show](left: T, right: T) -> str:\n\
    \    return to_str(left) + to_str(right)\n\n\
     def main()->unit:\n\
    \    print(render_pair(1, \"x\"))";
  expect_error "Show concrete type conflict" "E_TYPE_MISMATCH"
    "from std_io import print\n\n\
     def render_pair[T: Show](left: T, right: T) -> str:\n\
    \    return to_str(left) + to_str(right)\n\n\
     def main()->unit:\n\
    \    print(render_pair(1, \"x\"))";
  expect_error "Show required for to_str on type parameter" "E_TYPE_CONSTRAINT"
    "def render[T](value: T) -> str:\n    return to_str(value)";
  expect_error "Show invalid function" "E_TYPE_CONSTRAINT"
    "from std_io import print\n\n\
     def render[T: Show](value: T) -> str:\n\
    \    return to_str(value)\n\n\
     def main()->unit:\n\
    \    let f = fn(a: int): a\n\
    \    print(render(f))";
  expect_error "Show invalid exception" "E_TYPE_CONSTRAINT"
    "from std_io import print\n\n\
     exception E\n\
     def render[T: Show](value: T) -> str:\n\
    \    return to_str(value)\n\n\
     def main()->unit:\n\
    \    let e = E()\n\
    \    print(render(e))";
  expect_error "Show caller bound required" "E_TYPE_CONSTRAINT"
    "def render[T: Show](value: T) -> str:\n\
    \    return to_str(value)\n\
     def caller[T](value: T) -> str:\n\
    \    return render(value)";
  expect_error "Show Ordered does not imply Show" "E_TYPE_CONSTRAINT"
    "def render[T: Show](value: T) -> str:\n\
    \    return to_str(value)\n\
     def caller[T: Ordered](value: T) -> str:\n\
    \    return render(value)";
  expect_error "Show Eq does not imply Show" "E_TYPE_CONSTRAINT"
    "def render[T: Show](value: T) -> str:\n\
    \    return to_str(value)\n\
     def caller[T: Eq](value: T) -> str:\n\
    \    return render(value)";
  expect_error "Show Num does not imply Show" "E_TYPE_CONSTRAINT"
    "def render[T: Show](value: T) -> str:\n\
    \    return to_str(value)\n\
     def caller[T: Num](value: T) -> str:\n\
    \    return render(value)";
  expect_error "Show unknown constraint" "E_TYPE_CONSTRAINT"
    "def id[T: Display](a: T) -> T:\n    return a";
  expect_error "Show duplicate type parameter" "E_TYPE_PARAM"
    "def id[T: Show, T](a: T) -> T:\n    return a";
  let parsed =
    Pia__Parser.parse_source ~file:"test.pia"
      "def id[U](a: U) -> U:\n    return a"
  in
  let (func : Pia__Ast.function_decl) =
    match parsed.items with
    | [ Pia__Ast.Function func ] ->
        { func with type_param_constraints = [ ("T", [ "Show" ]) ] }
    | _ -> failwith "test setup"
  in
  let malformed = { parsed with items = [ Pia__Ast.Function func ] } in
  let rejected =
    try
      Pia__Checker.register_functions
        (Pia__Check_registry.registry ())
        "test" malformed
        (Pia__Check_types.aliases ())
        [] false;
      false
    with Pia__Check_error.Check_error error ->
      error.code = "E_TYPE_CONSTRAINT"
  in
  check "Show unknown type parameter constraint" rejected;
  expect_error "Show arity rejects extra argument" "E_TYPE_ARITY"
    "from std_io import print\n\n\
     def render[T: Show](value: T) -> str:\n\
    \    return to_str(value)\n\n\
     def main()->unit:\n\
    \    print(render(1, 2))";
  let contract_contents =
    {pia|
#[expose(render)]
def render[T: Show](value: T) -> str:
    return to_str(value)
|pia}
  in
  let render_contract () =
    Pia.contract_source ~source_name:"test.pia" ~contents:contract_contents
      ~options:snippet_options ()
  in
  match render_contract () with
  | Ok rendered -> (
      check "Show contract type_param_constraints"
        (string_contains rendered "\"name\":\"T\",\"constraints\":[\"Show\"]");
      match render_contract () with
      | Ok again -> check "Show contract reproducible" (again = rendered)
      | Error diagnostics ->
          check "Show contract reproducible" false;
          prerr_endline (Diagnostic.render_all diagnostics))
  | Error diagnostics ->
      check "Show contract type_param_constraints" false;
      prerr_endline (Diagnostic.render_all diagnostics)

let test_show_c_backend () =
  let directory = Filename.temp_file "pia-show" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "show.pia" in
  let source =
    {pia|from std_io import print


record Pair:
    value: int

enum Choice:
    Empty
    One(int)

def render[T: Show](value: T) -> str:
    return to_str(value)

def render_pair[T: Show](left: T, right: T) -> str:
    return to_str(left) + " " + to_str(right)

def main() -> unit:
    print(render(unit))
    print(render(true))
    print(render(1))
    print(render(1.5))
    print(render("x"))
    print(render(b"x"))
    print(render([1, 2]))
    print(render((1, "x")))
    print(render(Some(1)))
    print(render(Ok(1)))
    print(render(Err("x")))
    print(render(Pair(1)))
    print(render(Empty))
    print(render(One(1)))
    print(render_pair(1, 2))
    print(render_pair(Pair(1), Pair(2)))
|pia}
  in
  match
    Pia.build_source ~source_name ~contents:source ~options:snippet_options ()
  with
  | Error diagnostics ->
      check "Show C backend builds" false;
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
      check "Show C backend builds" true;
      check "Show C backend runs" (status = 0);
      check_string "Show C backend output"
        (String.concat "\n"
           [
             "unit";
             "true";
             "1";
             "1.5";
             "x";
             "x";
             "[1, 2]";
             "(1, x)";
             "Some(1)";
             "Ok(1)";
             "Err(x)";
             "Pair(value=1)";
             "Empty";
             "One(1)";
             "1 2";
             "Pair(value=1) Pair(value=2)";
             "";
           ])
        output;
      if status <> 0 then prerr_endline output

let test_eq_constraint () =
  check_ok
    "Eq type constraint checked body per-call inference concrete types caller"
    {pia|from std_io import print


record Pair:
    value: int

def same[T: Eq](a: T, b: T) -> bool:
    return a == b

def diff[T: Eq](a: T, b: T) -> bool:
    return a != b

def caller[T: Eq](a: T, b: T) -> bool:
    return same(a, b)

def main() -> unit:
    print(same(1, 1))
    print(same(1.5, 1.5))
    print(same("x", "x"))
    print(same(b"x", b"x"))
    print(same(unit, unit))
    print(same(true, false))
    print(same([1], [1]))
    print(same((1, "x"), (1, "x")))
    print(same(Some(1), Some(1)))
    print(same(Ok(1), Ok(1)))
    print(same(Pair(1), Pair(1)))
    print(diff(1, 2))
    print(caller(1, 1))
    print(caller("x", "x"))
|pia};
  expect_error "Eq concrete conflict" "E_TYPE_MISMATCH"
    "from std_io import print\n\n\
     def same[T: Eq](a: T, b: T) -> bool:\n\
    \    return a == b\n\n\
     def main()->unit:\n\
    \    print(same(1, \"x\"))";
  expect_error "Eq invalid function" "E_TYPE_CONSTRAINT"
    "from std_io import print\n\n\
     def same[T: Eq](a: T, b: T) -> bool:\n\
    \    return a == b\n\n\
     def main()->unit:\n\
    \    let f = fn(a: int): a\n\
    \    print(same(f, f))";
  expect_error "Eq invalid exception" "E_TYPE_CONSTRAINT"
    "from std_io import print\n\n\
     exception E\n\
     def same[T: Eq](a: T, b: T) -> bool:\n\
    \    return a == b\n\n\
     def main()->unit:\n\
    \    let e = E()\n\
    \    print(same(e, e))";
  expect_error "Eq caller bound required" "E_TYPE_CONSTRAINT"
    "def same[T: Eq](a: T, b: T) -> bool:\n\
    \    return a == b\n\
     def caller[T](a: T, b: T) -> bool:\n\
    \    return same(a, b)";
  expect_error "Eq Ordered does not imply Eq" "E_TYPE_CONSTRAINT"
    "def same[T: Eq](a: T, b: T) -> bool:\n\
    \    return a == b\n\
     def caller[T: Ordered](a: T, b: T) -> bool:\n\
    \    return same(a, b)";
  expect_error "Eq unknown constraint" "E_TYPE_CONSTRAINT"
    "def id[T: Equal](a: T) -> T:\n    return a";
  expect_error "Eq duplicate type parameter" "E_TYPE_PARAM"
    "def id[T: Eq, T](a: T) -> T:\n    return a";
  match
    Pia.contract_source ~source_name:"test.pia"
      ~contents:
        {pia|
#[expose(same)]
def same[T: Eq](a: T, b: T) -> bool:
    return a == b
|pia}
      ~options:snippet_options ()
  with
  | Ok rendered ->
      check "Eq contract type_param_constraints"
        (string_contains rendered "\"name\":\"T\",\"constraints\":[\"Eq\"]")
  | Error diagnostics ->
      check "Eq contract type_param_constraints" false;
      prerr_endline (Diagnostic.render_all diagnostics)

let test_num_constraint () =
  check_ok
    "Num type constraint checked arithmetic per-call inference numeric \
     concrete caller"
    {pia|from std_io import print


def add[T: Num](a: T, b: T) -> T:
    return a + b

def sub[T: Num](a: T, b: T) -> T:
    return a - b

def mul[T: Num](a: T, b: T) -> T:
    return a * b

def div[T: Num](a: T, b: T) -> T:
    return a / b

def neg[T: Num](a: T) -> T:
    return -a

def caller[T: Num](a: T, b: T) -> T:
    return add(a, b)

def main() -> unit:
    print(add(1, 2))
    print(sub(1, 2))
    print(mul(1, 2))
    print(div(1, 2))
    print(neg(1))
    print(add(1.5, 2.5))
    print(sub(1.5, 2.5))
    print(mul(1.5, 2.5))
    print(div(1.5, 2.5))
    print(neg(1.5))
    print(caller(1, 2))
    print(caller(1.5, 2.5))
    print(add(1, 2) + mul(3, 4))
|pia};
  expect_error "Num concrete conflict" "E_TYPE_MISMATCH"
    "from std_io import print\n\n\
     def add[T: Num](a: T, b: T) -> T:\n\
    \    return a + b\n\n\
     def main()->unit:\n\
    \    print(add(1, \"x\"))";
  expect_error "Num int float conflict" "E_TYPE_MISMATCH"
    "from std_io import print\n\n\
     def add[T: Num](a: T, b: T) -> T:\n\
    \    return a + b\n\n\
     def main()->unit:\n\
    \    print(add(1, 1.5))";
  expect_error "Num invalid unit" "E_TYPE_CONSTRAINT"
    "from std_io import print\n\n\
     def add[T: Num](a: T, b: T) -> T:\n\
    \    return a + b\n\n\
     def main()->unit:\n\
    \    print(add(unit, unit))";
  expect_error "Num invalid str" "E_TYPE_CONSTRAINT"
    "from std_io import print\n\n\
     def add[T: Num](a: T, b: T) -> T:\n\
    \    return a + b\n\n\
     def main()->unit:\n\
    \    print(add(\"x\", \"y\"))";
  expect_error "Num invalid list" "E_TYPE_CONSTRAINT"
    "from std_io import print\n\n\
     def add[T: Num](a: T, b: T) -> T:\n\
    \    return a + b\n\n\
     def main()->unit:\n\
    \    print(add([1], [2]))";
  expect_error "Num invalid function" "E_TYPE_CONSTRAINT"
    "from std_io import print\n\n\
     def add[T: Num](a: T, b: T) -> T:\n\
    \    return a + b\n\n\
     def main()->unit:\n\
    \    let f = fn(a: int): a\n\
    \    print(add(f, f))";
  expect_error "Num rejects modulo" "E_TYPE_MISMATCH"
    "def remainder[T: Num](a: T, b: T) -> T:\n    return a % b";
  expect_error "Num rejects ordering" "E_TYPE_MISMATCH"
    "def smaller[T: Num](a: T, b: T) -> bool:\n    return a < b";
  expect_error "Num caller bound required" "E_TYPE_CONSTRAINT"
    "def add[T: Num](a: T, b: T) -> T:\n\
    \    return a + b\n\
     def caller[T](a: T, b: T) -> T:\n\
    \    return add(a, b)";
  expect_error "Num Ordered does not imply Num" "E_TYPE_CONSTRAINT"
    "def add[T: Num](a: T, b: T) -> T:\n\
    \    return a + b\n\
     def caller[T: Ordered](a: T, b: T) -> T:\n\
    \    return add(a, b)";
  expect_error "Num Eq does not imply Num" "E_TYPE_CONSTRAINT"
    "def add[T: Num](a: T, b: T) -> T:\n\
    \    return a + b\n\
     def caller[T: Eq](a: T, b: T) -> T:\n\
    \    return add(a, b)";
  expect_error "Num unknown constraint" "E_TYPE_CONSTRAINT"
    "def id[T: Number](a: T) -> T:\n    return a";
  expect_error "Num duplicate type parameter" "E_TYPE_PARAM"
    "def id[T: Num, T](a: T) -> T:\n    return a";
  match
    Pia.contract_source ~source_name:"test.pia"
      ~contents:
        {pia|
#[expose(add)]
def add[T: Num](a: T, b: T) -> T:
    return a + b
|pia}
      ~options:snippet_options ()
  with
  | Ok rendered ->
      check "Num contract type_param_constraints"
        (string_contains rendered "\"name\":\"T\",\"constraints\":[\"Num\"]")
  | Error diagnostics ->
      check "Num contract type_param_constraints" false;
      prerr_endline (Diagnostic.render_all diagnostics)

let test_ordered_constraint () =
  check_ok
    "Ordered type constraint checked body per-call inference conflict-free \
     caller"
    {pia|from std_io import print


def min[T: Ordered](a: T, b: T) -> T:
    return a if a < b else b

def caller[T: Ordered](a: T, b: T) -> T:
    return min(a, b)

def main() -> unit:
    print(min(1, 2))
    print(min(1.5, 2.0))
    print(min("a", "b"))
    print(min(b"a", b"b"))
    print(caller(1, 2))
    print(caller("a", "b"))
|pia};
  expect_error "Ordered concrete conflict" "E_TYPE_CONSTRAINT"
    "from std_io import print\n\n\
     def min[T: Ordered](a: T, b: T) -> T:\n\
    \    return a if a < b else b\n\n\
     def main()->unit:\n\
    \    print(min(unit, unit))";
  expect_error "Ordered type conflict" "E_TYPE_MISMATCH"
    "from std_io import print\n\n\
     def min[T: Ordered](a: T, b: T) -> T:\n\
    \    return a if a < b else b\n\n\
     def main()->unit:\n\
    \    print(min(1, \"x\"))";
  expect_error "Ordered caller bound required" "E_TYPE_CONSTRAINT"
    "def min[T: Ordered](a: T, b: T) -> T:\n\
    \    return a if a < b else b\n\
     def caller[T](a: T, b: T) -> T:\n\
    \    return min(a, b)";
  expect_error "Ordered unknown constraint" "E_TYPE_CONSTRAINT"
    "def id[T: Frobnicate](a: T) -> T:\n    return a";
  expect_error "Ordered duplicate type parameter" "E_TYPE_PARAM"
    "def id[T: Ordered, T](a: T) -> T:\n    return a";
  expect_error "Ordered conflict inference" "E_TYPE_CONSTRAINT"
    "from std_io import print\n\n\
     def min[T: Ordered](a: T, b: T) -> T:\n\
    \    return a if a < b else b\n\n\
     def main()->unit:\n\
    \    print(min([1], [2]))";
  match
    Pia.contract_source ~source_name:"test.pia"
      ~contents:
        {pia|
#[expose(min)]
def min[T: Ordered](a: T, b: T) -> T:
    return a if a < b else b
|pia}
      ~options:snippet_options ()
  with
  | Ok rendered ->
      check "Ordered contract type_param_constraints"
        (string_contains rendered "\"type_params\":[\"T\"]"
        && string_contains rendered
             "\"name\":\"T\",\"constraints\":[\"Ordered\"]")
  | Error diagnostics ->
      check "Ordered contract type_param_constraints" false;
      prerr_endline (Diagnostic.render_all diagnostics)

let test_constraint_chaining () =
  let directory = Filename.temp_file "pia-chain" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "chain.pia" in
  let source =
    {pia|from std_io import print


def smaller[T: Ordered + Eq](a: T, b: T) -> T:
    if a == b:
        return a
    if a < b:
        return a
    return b

def show[T](value: T) -> str where T: Show + Ordered:
    return to_str(value)

def via_caller[T](a: T, b: T) -> T where T: Ordered + Eq:
    return smaller(a, b)

trait Sized:
    def size(value: Self) -> int

trait Named extends Sized:
    def name(value: Self) -> str

impl Sized for int:
    def size(value: int) -> int:
        return 42

impl Named for int:
    def name(value: int) -> str:
        return "int"

impl Sized for str:
    def size(value: str) -> int:
        return 100

impl Named for str:
    def name(value: str) -> str:
        return "str"

def both[X: Sized + Named](value: X) -> str:
    return name(value) + ":" + to_str(size(value))

def main() -> unit:
    print(smaller(3, 7))
    print(smaller(7, 3))
    print(smaller(5, 5))
    print(smaller("b", "a"))
    print(show(42))
    print(via_caller(1, 9))
    print(both(1))
    print(both("x"))
|pia}
  in
  match
    Pia.build_source ~source_name ~contents:source ~options:snippet_options ()
  with
  | Error diagnostics ->
      check "constraint chaining builds" false;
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
      check_string "constraint chaining output"
        (String.concat "\n"
           [ "3"; "3"; "5"; "a"; "42"; "1"; "int:42"; "str:100"; "" ])
        output;
      check "constraint chaining runs" (status = 0);
      if status <> 0 then prerr_endline output;
      Sys.remove artifact;
      expect_error "unknown constraint in chain is rejected" "E_TYPE_CONSTRAINT"
        {pia|
def f[T: Ordered + Nope](v: T) -> T:
    return v
|pia}

let test_type_param_constraints_on_types () =
  check_ok "record where Show satisfied at construction"
    {pia|
record Box[T] where T: Show:
    value: T

def main() -> unit:
    let b = Box(value=3)
    let c = Box(value="s")
|pia};
  check_ok "enum bracket chained constraints satisfied at construction"
    {pia|
enum Maybe[T: Show + Eq]:
    Just(v: T)
    Nothing

def main() -> unit:
    let a = Just(v=7)
    let b: Maybe[int] = Nothing
|pia};
  expect_error "record where trait violated at construction" "E_TYPE_CONSTRAINT"
    {pia|
trait Sized:
    def size(value: Self) -> int

impl Sized for int:
    def size(value: int) -> int:
        return 1

record SBox[T] where T: Sized:
    value: T

def main() -> unit:
    let _ = SBox(value=true)
|pia};
  expect_error "constructor propagation requires caller constraint"
    "E_TYPE_CONSTRAINT"
    {pia|
record Box[T] where T: Show:
    value: T

def bad[T](value: T) -> Box[T]:
    return Box(value=value)
|pia};
  expect_error "signature propagation requires constraint" "E_TYPE_CONSTRAINT"
    {pia|
record Box[T] where T: Show:
    value: T

def f[T](box: Box[T]) -> int:
    return 1
|pia};
  expect_error "nested field propagation requires constraint"
    "E_TYPE_CONSTRAINT"
    {pia|
record Box[T] where T: Show:
    value: T

record Outer[T]:
    inner: Box[T]
|pia};
  expect_error "unknown constraint on record is rejected" "E_TYPE_CONSTRAINT"
    {pia|
record Box[T] where T: Nope:
    value: T
|pia};
  expect_error "constraint on unknown record parameter is rejected"
    "E_TYPE_CONSTRAINT"
    {pia|
record Box[T] where U: Show:
    value: T
|pia};
  expect_error "duplicate constraint on record is rejected" "E_TYPE_CONSTRAINT"
    {pia|
record Box[T] where T: Show + Show:
    value: T
|pia};
  let directory = Filename.temp_file "pia-where-types" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "where_types.pia" in
  let source =
    {pia|from std_io import print


record Box[T] where T: Show:
    value: T

enum Maybe[T: Show + Eq]:
    Just(v: T)
    Nothing

def wrap[T: Show](value: T) -> Box[T]:
    return Box(value=value)

def unwrap[T: Show](box: Box[T]) -> T:
    return box.value

def show_maybe[T: Show + Eq](maybe: Maybe[T]) -> str:
    match maybe:
        case Just(v):
            return to_str(v)
        case Nothing:
            return "none"

def main() -> unit:
    print(wrap(42).value)
    print(unwrap(Box(value="hi")))
    print(to_str(Box(value=3)))
    print(show_maybe(Just(v=7)))
    let empty: Maybe[int] = Nothing
    print(show_maybe(empty))
|pia}
  in
  match
    Pia.build_source ~source_name ~contents:source ~options:snippet_options ()
  with
  | Error diagnostics ->
      check "type where constraints build" false;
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
      check_string "type where constraints output"
        (String.concat "\n" [ "42"; "hi"; "Box(value=3)"; "7"; "none"; "" ])
        output;
      check "type where constraints run" (status = 0);
      if status <> 0 then prerr_endline output;
      Sys.remove artifact;
      match
        Pia.contract_source ~source_name
          ~contents:
            {pia|
#[expose(Box)]

record Box[T] where T: Show:
    value: T
|pia}
          ~options:snippet_options ()
      with
      | Error _ -> check "type where contract renders constraints" false
      | Ok rendered ->
          check "type where contract renders constraints"
            (string_contains rendered
               "\"type_param_constraints\":[{\"name\":\"T\",\"constraints\":[\"Show\"]}]")
      )

let () =
  Harness.finish
    [
      test_num_constraint;
      test_clone_constraint;
      test_clone_c_backend;
      test_show_constraint;
      test_show_c_backend;
      test_eq_constraint;
      test_ordered_constraint;
      test_constraint_chaining;
      test_type_param_constraints_on_types;
    ]
