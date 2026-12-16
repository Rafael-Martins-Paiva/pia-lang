module Diagnostic = Pia.Diagnostic
module Source_file = Pia.Source_file
module Span = Pia.Span

open Harness

let test_user_defined_trait_constraints () =
  check_ok
    "user-defined trait registration propagation inference dispatch \
     multi-method checked impls"
    {pia|from std_io import print


record Pair:
    value: int

trait Render:
    def render(value: Self) -> str
    def label(value: Self) -> str

impl Render for int:
    def render(value: int) -> str:
        return to_str(value)

    def label(value: int) -> str:
        return "int"

impl Render for Pair:
    def render(value: Pair) -> str:
        return to_str(value.value)

    def label(value: Pair) -> str:
        return "pair"

def render_it[T](value: T) -> str where T: Render:
    return render(value)

def render_with_label[T](value: T) -> str where T: Render:
    return render(value) + ":" + label(value)

def caller[T](value: T) -> str where T: Render:
    return render_with_label(value)

def main() -> unit:
    print(render(1))
    print(render(Pair(1)))
    let value = 1
    print(value.render())
    print(render_it(1))
    print(render_it(Pair(1)))
    print(render_it(1))
    print(render_it(Pair(1)))
    print(render_with_label(1))
    print(render_with_label(Pair(1)))
    print(caller(1))
    print(caller(Pair(1)))
|pia};
  expect_error "trait rejects concrete invalid type" "E_TYPE_CONSTRAINT"
    "from std_io import print\n\ntrait Render:\n\
    \    def render(value: Self) -> str\n\
     impl Render for int:\n\
    \    def render(value: int) -> str:\n\
    \        return to_str(value)\n\
     def main()->unit:\n\
    \    print(render(1.5))";
  expect_error "trait rejects concrete type conflict" "E_TYPE_MISMATCH"
    "from std_io import print\n\ntrait Render:\n\
    \    def render(left: Self, right: Self) -> bool\n\
     impl Render for int:\n\
    \    def render(left: int, right: int) -> bool:\n\
    \        return left == right\n\
     def main()->unit:\n\
    \    print(render(1, \"x\"))";
  expect_error "trait rejects type argument conflict" "E_TYPE_MISMATCH"
    "from std_io import print\n\ntrait Render:\n\
    \    def render(left: Self, right: Self) -> bool\n\
     impl Render for int:\n\
    \    def render(left: int, right: int) -> bool:\n\
    \        return left == right\n\
     def main()->unit:\n\
    \    print(render(1, \"x\"))";
  expect_error "trait rejects caller missing bound" "E_TYPE_CONSTRAINT"
    "trait Render:\n\
    \    def render(value: Self) -> str\n\
     def caller[T](value: T) -> str:\n\
    \    return render(value)";
  expect_error "trait rejects caller wrong bound" "E_TYPE_CONSTRAINT"
    "trait Render:\n\
    \    def render(value: Self) -> str\n\
     def caller[T](value: T) -> str where T: Eq:\n\
    \    return render(value)";
  expect_error "trait rejects unknown type parameter" "E_TYPE_CONSTRAINT"
    "trait Render:\n\
    \    def render(value: Self) -> str\n\
     def id[T](a: T) -> T where U: Render:\n\
    \    return a";
  expect_error "trait rejects unknown type constraint" "E_TYPE_CONSTRAINT"
    "def id[T](a: T) -> T where T: Nope:\n    return a";
  expect_error "trait rejects duplicate type parameter" "E_TYPE_PARAM"
    "trait Render:\n\
    \    def render(value: Self) -> str\n\
     def id[T, T](a: T) -> T where T: Render:\n\
    \    return a";
  expect_error "trait rejects duplicate constraint" "E_TYPE_CONSTRAINT"
    "trait Render:\n\
    \    def render(value: Self) -> str\n\
     def id[T](a: T) -> T where T: Render, T: Render:\n\
    \    return a";
  expect_error "trait rejects arity conflict" "E_TYPE_ARITY"
    "trait Render:\n\
    \    def render(value: Self) -> str\n\
     def id[T](a: T) -> T where T: Render:\n\
    \    return render(a, a)";
  expect_error "trait rejects invalid impl target" "E_TRAIT_IMPL_TARGET"
    "trait Render:\n\
    \    def render(value: Self) -> str\n\
     impl Render for int -> int:\n\
    \    def render(value: int -> int) -> str:\n\
    \        return to_str(value)";
  expect_error "trait rejects unknown trait impl" "E_TRAIT_UNKNOWN"
    "impl Nope for int:\n\
    \    def render(value: int) -> str:\n\
    \        return to_str(value)";
  expect_error "trait rejects unknown method impl" "E_TRAIT_METHOD"
    "trait Render:\n\
    \    def render(value: Self) -> str\n\
     impl Render for int:\n\
    \    def nope(value: int) -> str:\n\
    \        return to_str(value)\n\
    \    def render(value: int) -> str:\n\
    \        return to_str(value)";
  expect_error "trait rejects missing method impl" "E_TRAIT_METHOD_MISSING"
    "trait Render:\n\
    \    def render(value: Self) -> str\n\
    \    def label(value: Self) -> str\n\
     impl Render for int:\n\
    \    def render(value: int) -> str:\n\
    \        return to_str(value)";
  expect_error "trait rejects duplicate impl" "E_TRAIT_IMPL_DUPLICATE"
    "trait Render:\n\
    \    def render(value: Self) -> str\n\
     impl Render for int:\n\
    \    def render(value: int) -> str:\n\
    \        return to_str(value)\n\
     impl Render for int:\n\
    \    def render(value: int) -> str:\n\
    \        return to_str(value)";
  expect_error "trait rejects impl param mismatch" "E_TRAIT_IMPL_MISMATCH"
    "trait Render:\n\
    \    def render(value: Self) -> int\n\
     impl Render for int:\n\
    \    def render(value: str) -> int:\n\
    \        return 1";
  expect_error "trait rejects impl return mismatch" "E_TRAIT_IMPL_MISMATCH"
    "trait Render:\n\
    \    def render(value: Self) -> str\n\
     impl Render for int:\n\
    \    def render(value: int) -> int:\n\
    \        return value";
  expect_error "trait rejects impl arity mismatch" "E_TYPE_ARITY"
    "trait Render:\n\
    \    def render(value: Self) -> str\n\
     impl Render for int:\n\
    \    def render(value: int, extra: int) -> str:\n\
    \        return to_str(value)";
  expect_error "trait rejects ambiguous method" "E_TRAIT_METHOD_AMBIGUOUS"
    "from std_io import print\n\ntrait Render:\n\
    \    def render(value: Self) -> str\n\
     impl Render for int:\n\
    \    def render(value: int) -> str:\n\
    \        return to_str(value)\n\
     trait Showable:\n\
    \    def render(value: Self) -> str\n\
     impl Showable for int:\n\
    \    def render(value: int) -> str:\n\
    \        return to_str(value)\n\
     def main()->unit:\n\
    \    print(render(1))";
  match
    Pia.contract_source ~source_name:"test.pia"
      ~contents:
        {pia|
#[expose(Render, render_it)]
trait Render:
    def render(value: Self) -> str

impl Render for int:
    def render(value: int) -> str:
        return to_str(value)

def render_it[T](value: T) -> str where T: Render:
    return render(value)
|pia}
      ~options:Pia.Driver.default_options ()
  with
  | Ok rendered -> (
      check "trait contract type_param_constraints"
        (string_contains rendered
           "\"name\":\"T\",\"constraints\":[\"test::Render\"]");
      check "trait contract type_params"
        (string_contains rendered "\"type_params\":[\"T\"]");
      check "trait contract kind + methods + implementations"
        (string_contains rendered "\"kind\":\"trait\""
        && string_contains rendered "\"name\":\"Render\""
        && string_contains rendered "\"type_signature\":\"(Self) -> str\""
        && string_contains rendered
             "\"implementations\":[{\"target\":\"int\""
        && string_contains rendered "\"methods\":[\"render\"]");
      match
        Pia.contract_source ~source_name:"test.pia"
          ~contents:
            {pia|
#[expose(Render, render_it)]
trait Render:
    def render(value: Self) -> str

impl Render for int:
    def render(value: int) -> str:
        return to_str(value)

def render_it[T](value: T) -> str where T: Render:
    return render(value)
|pia}
          ~options:Pia.Driver.default_options ()
      with
      | Ok again -> check "trait contract reproducible" (again = rendered)
      | Error diagnostics ->
          check "trait contract reproducible" false;
          prerr_endline (Diagnostic.render_all diagnostics))
  | Error diagnostics ->
      check "trait contract type_param_constraints" false;
      prerr_endline (Diagnostic.render_all diagnostics)

let test_user_defined_trait_c_backend () =
  let directory = Filename.temp_file "pia-trait" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "trait.pia" in
  let source =
    {pia|from std_io import print


record Pair:
    value: int

trait Render:
    def render(value: Self) -> str

impl Render for int:
    def render(value: int) -> str:
        return to_str(value)

impl Render for Pair:
    def render(value: Pair) -> str:
        return to_str(value.value)

def render_it[T](value: T) -> str where T: Render:
    return render(value)

def main() -> unit:
    print(render_it(1))
    print(render_it(Pair(1)))
    print(render(1))
    print(render(Pair(1)))
|pia}
  in
  match
    Pia.build_source ~source_name ~contents:source
      ~options:Pia.Driver.default_options ()
  with
  | Error diagnostics ->
      check "trait C backend builds" false;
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
      check "trait C backend builds" true;
      check "trait C backend runs" (status = 0);
      check_string "trait C backend output"
        (String.concat "\n" [ "1"; "1"; "1"; "1"; "" ])
        output;
      if status <> 0 then prerr_endline output

let test_container_trait_type_arguments () =
  check_ok
    "checked trait type params impl type args inference propagation conflicts"
    {pia|from std_io import print


trait Container[T]:
    def first(value: Self) -> T

impl Container[int] for list[int]:
    def first(value: list[int]) -> int:
        return 1

impl Container[str] for list[str]:
    def first(value: list[str]) -> str:
        return "x"

def first_int[X](input: X) -> int where X: Container[int]:
    return first(input)

def first_str[X](input: X) -> str where X: Container[str]:
    return first(input)

def first_it[X, T](input: X) -> T where X: Container[T]:
    return first(input)

def caller[X](input: X) -> int where X: Container[int]:
    return first_int(input)

def main() -> unit:
    print(first([1]))
    print(first(["x"]))
    print(first_int([1]))
    print(first_str(["x"]))
    print(first_int([1]))
    print(first_str(["x"]))
    print(caller([1]))
|pia};
  check_ok "trait type args permit matching checked type args"
    "trait Container[T]:\n\
    \    def first(value: Self) -> T\n\
     impl Container[int] for list[int]:\n\
    \    def first(value: list[int]) -> int:\n\
    \        return 1";
  expect_error "trait rejects concrete type argument mismatch"
    "E_TYPE_CONSTRAINT"
    "from std_io import print\n\ntrait Container[T]:\n\
    \    def first(value: Self) -> T\n\
     impl Container[int] for list[int]:\n\
    \    def first(value: list[int]) -> int:\n\
    \        return 1\n\
     def main()->unit:\n\
    \    print(first([\"x\"]))";
  expect_error "trait rejects concrete type argument conflict" "E_TYPE_MISMATCH"
    "from std_io import print\n\ntrait Container[T]:\n\
    \    def first(value: Self) -> T\n\
     impl Container[int] for list[int]:\n\
    \    def first(value: list[int]) -> int:\n\
    \        return 1\n\
     def main()->unit:\n\
    \    print(first([1, \"x\"]))";
  expect_error "trait rejects where type argument mismatch" "E_TYPE_CONSTRAINT"
    "from std_io import print\n\ntrait Container[T]:\n\
    \    def first(value: Self) -> T\n\
     impl Container[int] for list[int]:\n\
    \    def first(value: list[int]) -> int:\n\
    \        return 1\n\
     def first_int[X](input: X) -> int where X: Container[int]:\n\
    \    return first(input)\n\
     def main()->unit:\n\
    \    print(first_int([\"x\"]))";
  expect_error "trait rejects where type argument conflict" "E_TYPE_MISMATCH"
    "from std_io import print\n\ntrait Container[T]:\n\
    \    def first(value: Self) -> T\n\
     impl Container[int] for list[int]:\n\
    \    def first(value: list[int]) -> int:\n\
    \        return 1\n\
     def first_int[X](input: X) -> int where X: Container[int]:\n\
    \    return first(input)\n\
     def main()->unit:\n\
    \    print(first_int([1, \"x\"]))";
  expect_error "trait rejects wrong where type argument" "E_TYPE_CONSTRAINT"
    "from std_io import print\n\ntrait Container[T]:\n\
    \    def first(value: Self) -> T\n\
     impl Container[int] for list[int]:\n\
    \    def first(value: list[int]) -> int:\n\
    \        return 1\n\
     def first_str[X](input: X) -> str where X: Container[str]:\n\
    \    return first(input)\n\
     def main()->unit:\n\
    \    print(first_str([1]))";
  expect_error "trait rejects unknown where type argument" "E_TYPE_UNKNOWN"
    "trait Container[T]:\n\
    \    def first(value: Self) -> T\n\
     def first_int[X](input: X) -> int where X: Container[Nope]:\n\
    \    return 1";
  expect_error "trait rejects where type argument arity" "E_TYPE_ARITY"
    "trait Container[T]:\n\
    \    def first(value: Self) -> T\n\
     def first_int[X](input: X) -> int where X: Container[int, str]:\n\
    \    return 1";
  expect_error "trait rejects missing where type argument" "E_TYPE_ARITY"
    "trait Container[T]:\n\
    \    def first(value: Self) -> T\n\
     def first_int[X](input: X) -> int where X: Container:\n\
    \    return 1";
  expect_error "trait rejects impl type argument arity" "E_TYPE_ARITY"
    "trait Container[T]:\n\
    \    def first(value: Self) -> T\n\
     impl Container[int, str] for list[int]:\n\
    \    def first(value: list[int]) -> int:\n\
    \        return 1";
  expect_error "trait rejects impl type argument unknown" "E_TYPE_UNKNOWN"
    "trait Container[T]:\n\
    \    def first(value: Self) -> T\n\
     impl Container[Nope] for list[int]:\n\
    \    def first(value: list[int]) -> int:\n\
    \        return 1";
  expect_error "trait rejects impl type argument mismatch"
    "E_TRAIT_IMPL_MISMATCH"
    "trait Container[T]:\n\
    \    def first(value: Self) -> T\n\
     impl Container[str] for list[int]:\n\
    \    def first(value: list[int]) -> int:\n\
    \        return 1";
  expect_error "trait rejects impl return type argument mismatch"
    "E_TRAIT_IMPL_MISMATCH"
    "trait Container[T]:\n\
    \    def first(value: Self) -> T\n\
     impl Container[int] for list[int]:\n\
    \    def first(value: list[int]) -> str:\n\
    \        return \"x\"";
  expect_error "trait rejects duplicate trait type parameter" "E_TYPE_PARAM"
    "trait Container[T, T]:\n    def first(value: Self) -> T";
  expect_error "trait rejects duplicate impl type instantiation"
    "E_TRAIT_IMPL_DUPLICATE"
    "trait Container[T]:\n\
    \    def first(value: Self) -> T\n\
     impl Container[int] for list[int]:\n\
    \    def first(value: list[int]) -> int:\n\
    \        return 1\n\
     impl Container[int] for list[int]:\n\
    \    def first(value: list[int]) -> int:\n\
    \        return 1";
  match
    Pia.contract_source ~source_name:"test.pia"
      ~contents:
        {pia|
#[expose(Container, first_int, first_it)]
trait Container[T]:
    def first(value: Self) -> T

impl Container[int] for list[int]:
    def first(value: list[int]) -> int:
        return 1

def first_int[X](input: X) -> int where X: Container[int]:
    return first(input)

def first_it[X, T](input: X) -> T where X: Container[T]:
    return first(input)
|pia}
      ~options:Pia.Driver.default_options ()
  with
  | Ok rendered -> (
      check "container contract kind"
        (string_contains rendered "\"kind\":\"trait\"");
      check "container contract rendered checked type argument"
        (string_contains rendered
           "\"name\":\"X\",\"constraints\":[\"test::Container[int]\"]");
      check "container contract type param propagation"
        (string_contains rendered
           "\"name\":\"X\",\"constraints\":[\"test::Container[T]\"]");
      check "container contract trait type_params"
        (string_contains rendered "\"name\":\"Container\""
        && string_contains rendered "\"type_params\":[\"T\"]");
      check "container contract impl target"
        (string_contains rendered
           "\"implementations\":[{\"target\":\"list[int]\""
        && string_contains rendered
             "\"trait_type_args\":[\"int\"]");
      match
        Pia.contract_source ~source_name:"test.pia"
          ~contents:
            {pia|
#[expose(Container, first_int, first_it)]
trait Container[T]:
    def first(value: Self) -> T

impl Container[int] for list[int]:
    def first(value: list[int]) -> int:
        return 1

def first_int[X](input: X) -> int where X: Container[int]:
    return first(input)

def first_it[X, T](input: X) -> T where X: Container[T]:
    return first(input)
|pia}
          ~options:Pia.Driver.default_options ()
      with
      | Ok again -> check "container contract reproducible" (again = rendered)
      | Error diagnostics ->
          check "container contract reproducible" false;
          prerr_endline (Diagnostic.render_all diagnostics))
  | Error diagnostics ->
      check "container contract checked type args" false;
      prerr_endline (Diagnostic.render_all diagnostics)

let test_container_trait_c_backend () =
  let directory = Filename.temp_file "pia-container" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "container.pia" in
  let source =
    {pia|from std_io import print


trait Container[T]:
    def first(value: Self) -> T

impl Container[int] for list[int]:
    def first(value: list[int]) -> int:
        return 1

impl Container[str] for list[str]:
    def first(value: list[str]) -> str:
        return "x"

def first_int[X](input: X) -> int where X: Container[int]:
    return first(input)

def first_str[X](input: X) -> str where X: Container[str]:
    return first(input)

def main() -> unit:
    print(first_int([1]))
    print(first_str(["x"]))
    print(first([1]))
    print(first(["x"]))
|pia}
  in
  match
    Pia.build_source ~source_name ~contents:source
      ~options:Pia.Driver.default_options ()
  with
  | Error diagnostics ->
      check "container C backend builds" false;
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
      check "container C backend builds" true;
      check "container C backend runs" (status = 0);
      check_string "container C backend output"
        (String.concat "\n" [ "1"; "x"; "1"; "x"; "" ])
        output;
      if status <> 0 then prerr_endline output

let test_checked_kind_runtime_dictionaries () =
  let directory = Filename.temp_file "pia-checked-kind-dict" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "checked-kind-dict.pia" in
  let source =
    {pia|from std_io import print


record Pair:
    value: int

enum Choice:
    Empty
    One(int)

def ordered[T: Ordered](a: T, b: T) -> bool:
    return a < b

def eq[T: Eq](a: T, b: T) -> bool:
    return a == b

def num[T: Num](a: T, b: T) -> T:
    return a + b - a * b + a / b

def num_neg[T: Num](value: T) -> T:
    return -value

def show[T: Show](value: T) -> str:
    return to_str(value)

def cloned[T: Clone](value: T) -> T:
    return clone(value)

def ordered_caller[T: Ordered](a: T, b: T) -> bool:
    let f = ordered
    let g = f
    return g(a, b)

def eq_shadowed[T: Eq](a: T, b: T) -> bool:
    let f = eq
    if true:
        let f = 1
        print(f)
    return f(a, b)

def show_alias[T: Show](value: T) -> str:
    let f = show
    let g = f
    return g(value)

def cloned_alias[T: Clone](value: T) -> T:
    let f = cloned
    return f(value)

def num_alias[T: Num](a: T, b: T) -> T:
    let f = num
    return f(a, b)

def main() -> unit:
    print(ordered(1, 2))
    print(ordered(1.5, 2.5))
    print(ordered("a", "b"))
    print(ordered(b"a", b"b"))
    print(ordered_caller(1, 2))
    print(ordered_caller("a", "b"))
    print(eq(unit, unit))
    print(eq(true, true))
    print(eq(1, 1))
    print(eq(1.5, 1.5))
    print(eq("x", "x"))
    print(eq(b"x", b"x"))
    print(eq([1], [1]))
    print(eq((1, "x"), (1, "x")))
    print(eq(Some(1), Some(1)))
    print(eq(Ok(1), Ok(1)))
    print(eq(Err("x"), Err("x")))
    print(eq(Pair(1), Pair(1)))
    print(eq(Empty, Empty))
    print(eq(One(1), One(1)))
    print(eq_shadowed(1, 1))
    print(eq_shadowed("x", "x"))
    print(num(1, 2))
    print(num(1.5, 2.5))
    print(num_alias(1, 2))
    print(num_alias(1.5, 2.5))
    print(num_neg(1))
    print(num_neg(1.5))
    print(show(unit))
    print(show(true))
    print(show(1))
    print(show(1.5))
    print(show("x"))
    print(show(b"x"))
    print(show([1]))
    print(show((1, "x")))
    print(show(Some(1)))
    print(show(Ok(1)))
    print(show(Err("x")))
    print(show(Pair(1)))
    print(show(Empty))
    print(show(One(1)))
    print(show_alias(1))
    print(show_alias(1.5))
    print(cloned(unit))
    print(cloned(1))
    print(cloned(1.5))
    print(cloned("x"))
    print(cloned(b"x"))
    print(cloned([1]))
    print(cloned((1, "x")))
    print(cloned(Some(1)))
    print(cloned(Ok(1)))
    print(cloned(Err("x")))
    print(cloned(Pair(1)))
    print(cloned(Empty))
    print(cloned(One(1)))
    print(cloned_alias(1))
    print(cloned_alias("x"))
|pia}
  in
  match
    Pia.build_source ~source_name ~contents:source
      ~options:Pia.Driver.default_options ()
  with
  | Error diagnostics ->
      check "checked kind runtime dictionary C backend builds" false;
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
      check "checked kind runtime dictionary C backend builds" true;
      check "checked kind runtime dictionary C backend runs" (status = 0);
      let generated_c =
        let generated_c_path = artifact ^ ".c" in
        let channel = open_in_bin generated_c_path in
        Fun.protect
          ~finally:(fun () -> close_in_noerr channel)
          (fun () -> really_input_string channel (in_channel_length channel))
      in
      check "checked kind generated concrete keyed Ordered int"
        (string_contains generated_c
           "__trait_dispatch_Ordered_less_concrete_int");
      check "checked kind shared Ordered dictionary"
        (string_contains generated_c "__pia_dict_T_Ordered"
        || string_contains generated_c "__pia_dict_X_Ordered");
      check "checked kind no per-operation dictionary keys"
        ((not (string_contains generated_c "__pia_dict_T_Ordered_less"))
        && not (string_contains generated_c "__pia_dict_T_Ordered_less_equal"));
      check "checked kind shared Eq dictionary"
        (string_contains generated_c "__pia_dict_T_Eq"
        || string_contains generated_c "__pia_dict_X_Eq");
      check "checked kind shared Num dictionary"
        (string_contains generated_c "__pia_dict_T_Num"
        || string_contains generated_c "__pia_dict_X_Num");
      check "checked kind shared Show dictionary"
        (string_contains generated_c "__pia_dict_T_Show"
        || string_contains generated_c "__pia_dict_X_Show");
      check "checked kind shared Clone dictionary"
        (string_contains generated_c "__pia_dict_T_Clone"
        || string_contains generated_c "__pia_dict_X_Clone");
      check "checked kind generated concrete keyed Ordered float"
        (string_contains generated_c
           "__trait_dispatch_Ordered_less_concrete_float");
      check "checked kind generated concrete keyed Ordered str"
        (string_contains generated_c
           "__trait_dispatch_Ordered_less_concrete_str");
      check "checked kind generated concrete keyed Ordered bytes"
        (string_contains generated_c
           "__trait_dispatch_Ordered_less_concrete_bytes");
      check "checked kind generated concrete keyed Eq unit"
        (string_contains generated_c "__trait_dispatch_Eq_equal_concrete_unit");
      check "checked kind generated concrete keyed Eq bool"
        (string_contains generated_c "__trait_dispatch_Eq_equal_concrete_bool");
      check "checked kind generated concrete keyed Eq list[int]"
        (string_contains generated_c
           "__trait_dispatch_Eq_equal_concrete_list_int_");
      check "checked kind generated matching key list[int]"
        (string_contains generated_c
           "pia_dictionary_key_is(pia_dict_key, \"list[int]\")");
      check "checked kind generated concrete keyed Eq tuple"
        (string_contains generated_c
           "__trait_dispatch_Eq_equal_concrete__int__str_");
      check "checked kind generated matching key rendered tuple"
        (string_contains generated_c
           "pia_dictionary_key_is(pia_dict_key, \"(int, str)\")");
      check "checked kind generated concrete keyed Eq option"
        (string_contains generated_c
           "__trait_dispatch_Eq_equal_concrete_option_int_");
      check "checked kind generated concrete keyed Eq result"
        (string_contains generated_c
           "__trait_dispatch_Eq_equal_concrete_result_int____");
      check "checked kind generated concrete keyed Eq record"
        (string_contains generated_c "::Pair");
      check "checked kind generated concrete keyed Eq enum"
        (string_contains generated_c "::Choice");
      check "checked kind generated concrete keyed Num int"
        (string_contains generated_c "__trait_dispatch_Num_add_concrete_int");
      check "checked kind generated concrete keyed Num float"
        (string_contains generated_c "__trait_dispatch_Num_add_concrete_float");
      check "checked kind generated concrete keyed Show list[int]"
        (string_contains generated_c
           "__trait_dispatch_Show_to_str_concrete_list_int_");
      check "checked kind generated concrete keyed Clone list[int]"
        (string_contains generated_c
           "__trait_dispatch_Clone_clone_concrete_list_int_");
      check "checked kind generated no checked trait implementation"
        (string_contains generated_c "no checked trait implementation");
      check "checked kind generated no universal key fallback"
        (not
           (string_contains generated_c
              "if (pia_dict_key.tag == P_STR && pia_dict_key.data != NULL) \
               return pia_bool(pia_compare(a0, a1) < 0);"));
      check_string "checked kind runtime dictionary C backend output"
        (String.concat "\n"
           [
             "true";
             "true";
             "true";
             "true";
             "true";
             "true";
             "true";
             "true";
             "true";
             "true";
             "true";
             "true";
             "true";
             "true";
             "true";
             "true";
             "true";
             "true";
             "true";
             "true";
             "1";
             "true";
             "1";
             "true";
             "1";
             "0.85";
             "1";
             "0.85";
             "-1";
             "-1.5";
             "unit";
             "true";
             "1";
             "1.5";
             "x";
             "x";
             "[1]";
             "(1, x)";
             "Some(1)";
             "Ok(1)";
             "Err(x)";
             "Pair(value=1)";
             "Empty";
             "One(1)";
             "1";
             "1.5";
             "unit";
             "1";
             "1.5";
             "x";
             "x";
             "[1]";
             "(1, x)";
             "Some(1)";
             "Ok(1)";
             "Err(x)";
             "Pair(value=1)";
             "Empty";
             "One(1)";
             "1";
             "x";
             "";
           ])
        output;
      if status <> 0 then prerr_endline output

let test_checked_associated_types () =
  check_ok
    "associated types registration Self propagation inference valid matching"
    {pia|from std_io import print


trait Container[T]:
    type Item
    def first(value: Self) -> Self::Item
    def replace(value: Self, replacement: Self::Item) -> Self::Item

impl Container[int] for list[int]:
    type Item = int
    def first(value: list[int]) -> int:
        return 1

    def replace(value: list[int], replacement: int) -> int:
        return replacement

impl Container[str] for list[str]:
    type Item = str
    def first(value: list[str]) -> str:
        return "x"

    def replace(value: list[str], replacement: str) -> str:
        return replacement

def first_item[X](input: X) -> X::Item where X: Container[int]:
    return first(input)

def first_it[X](input: X) -> X::Item where X: Container[int]:
    return replace(input, first(input))

def caller[X](input: X) -> X::Item where X: Container[int]:
    return first_item(input)

def main() -> unit:
    print(first([1]))
    print(first(["x"]))
    print(replace([1], 2))
    print(replace(["x"], "y"))
    print(first_item([1]))
    print(first_it([1]))
    print(caller([1]))
|pia};
  expect_error "associated rejects unknown projection type" "E_TYPE_UNKNOWN"
    "trait Container[T]:\n\
    \    type Item\n\
    \    def first(value: Self) -> Self::Item\n\
     def f[X](value: X) -> X::Nope where X: Container[int]:\n\
    \    return value";
  expect_error "associated rejects projection on unconstrained type"
    "E_TYPE_UNKNOWN" "def f[X](value: X) -> X::Item:\n    return value";
  expect_error "associated rejects projection on wrong trait" "E_TYPE_UNKNOWN"
    "trait Container[T]:\n\
    \    type Item\n\
    \    def first(value: Self) -> Self::Item\n\
     trait Render:\n\
    \    def render(value: Self) -> str\n\
     def f[X](value: X) -> X::Item where X: Render:\n\
    \    return value";
  expect_error "associated rejects Self projection on unknown associated"
    "E_TYPE_UNKNOWN"
    "trait Container[T]:\n    def first(value: Self) -> Self::Item";
  expect_error "associated rejects concrete type argument conflict"
    "E_TYPE_MISMATCH"
    "from std_io import print\n\ntrait Container[T]:\n\
    \    type Item\n\
    \    def first(value: Self) -> Self::Item\n\
     impl Container[int] for list[int]:\n\
    \    type Item = int\n\
    \    def first(value: list[int]) -> int:\n\
    \        return 1\n\
     def first_item[X](input: X) -> X::Item where X: Container[int]:\n\
    \    return first(input)\n\
     def main()->unit:\n\
    \    print(first_item([1, \"x\"]))";
  expect_error "associated rejects return type conflict" "E_TYPE_MISMATCH"
    "trait Container[T]:\n\
    \    type Item\n\
    \    def first(value: Self) -> Self::Item\n\
     impl Container[int] for list[int]:\n\
    \    type Item = int\n\
    \    def first(value: list[int]) -> int:\n\
    \        return 1\n\
     def first_item[X](input: X) -> X::Item where X: Container[int]:\n\
    \    return \"x\"";
  expect_error "associated rejects impl type conflict" "E_TRAIT_IMPL_MISMATCH"
    "trait Container[T]:\n\
    \    type Item\n\
    \    def first(value: Self) -> Self::Item\n\
     impl Container[int] for list[int]:\n\
    \    type Item = int\n\
    \    def first(value: list[int]) -> str:\n\
    \        return \"x\"";
  expect_error "associated rejects impl type mismatch" "E_TRAIT_IMPL_MISMATCH"
    "trait Container[T]:\n\
    \    type Item\n\
    \    def first(value: Self) -> Self::Item\n\
     impl Container[int] for list[int]:\n\
    \    type Item = str\n\
    \    def first(value: list[int]) -> int:\n\
    \        return 1";
  expect_error "associated rejects impl unknown associated"
    "E_TRAIT_ASSOC_UNKNOWN"
    "trait Container[T]:\n\
    \    type Item\n\
    \    def first(value: Self) -> Self::Item\n\
     impl Container[int] for list[int]:\n\
    \    type Item = int\n\
    \    type Nope = int\n\
    \    def first(value: list[int]) -> int:\n\
    \        return 1";
  expect_error "associated rejects impl missing associated"
    "E_TRAIT_ASSOC_MISSING"
    "trait Container[T]:\n\
    \    type Item\n\
    \    def first(value: Self) -> Self::Item\n\
     impl Container[int] for list[int]:\n\
    \    def first(value: list[int]) -> int:\n\
    \        return 1";
  expect_error "associated rejects impl duplicate associated"
    "E_TRAIT_ASSOC_DUPLICATE"
    "trait Container[T]:\n\
    \    type Item\n\
    \    def first(value: Self) -> Self::Item\n\
     impl Container[int] for list[int]:\n\
    \    type Item = int\n\
    \    type Item = int\n\
    \    def first(value: list[int]) -> int:\n\
    \        return 1";
  expect_error "associated rejects trait duplicate associated" "E_TYPE_PARAM"
    "trait Container[T]:\n\
    \    type Item\n\
    \    type Item\n\
    \    def first(value: Self) -> Self::Item";
  expect_error "associated rejects trait type param conflict" "E_TYPE_PARAM"
    "trait Container[Item]:\n\
    \    type Item\n\
    \    def first(value: Self) -> Self::Item";
  match
    Pia.contract_source ~source_name:"test.pia"
      ~contents:
        {pia|
#[expose(Container, first_item)]
trait Container[T]:
    type Item
    def first(value: Self) -> Self::Item

impl Container[int] for list[int]:
    type Item = int
    def first(value: list[int]) -> int:
        return 1

def first_item[X](input: X) -> X::Item where X: Container[int]:
    return first(input)
|pia}
      ~options:Pia.Driver.default_options ()
  with
  | Ok rendered -> (
      check "associated contract Self projection"
        (string_contains rendered "\"type_signature\":\"(Self) -> Self::Item\"");
      check "associated contract X projection"
        (string_contains rendered "\"type_signature\":\"(X) -> X::Item\"");
      match
        Pia.contract_source ~source_name:"test.pia"
          ~contents:
            {pia|
#[expose(Container, first_item)]
trait Container[T]:
    type Item
    def first(value: Self) -> Self::Item

impl Container[int] for list[int]:
    type Item = int
    def first(value: list[int]) -> int:
        return 1

def first_item[X](input: X) -> X::Item where X: Container[int]:
    return first(input)
|pia}
          ~options:Pia.Driver.default_options ()
      with
      | Ok again -> check "associated contract reproducible" (again = rendered)
      | Error diagnostics ->
          check "associated contract reproducible" false;
          prerr_endline (Diagnostic.render_all diagnostics))
  | Error diagnostics ->
      check "associated contract projections" false;
      prerr_endline (Diagnostic.render_all diagnostics)

let test_checked_associated_types_c_backend () =
  let directory = Filename.temp_file "pia-associated" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "associated.pia" in
  let source =
    {pia|from std_io import print


trait Container[T]:
    type Item
    def first(value: Self) -> Self::Item

impl Container[int] for list[int]:
    type Item = int
    def first(value: list[int]) -> int:
        return 1

impl Container[str] for list[str]:
    type Item = str
    def first(value: list[str]) -> str:
        return "x"

def first_item[X](input: X) -> X::Item where X: Container[int]:
    return first(input)

def main() -> unit:
    print(first_item([1]))
    print(first([1]))
    print(first(["x"]))
|pia}
  in
  match
    Pia.build_source ~source_name ~contents:source
      ~options:Pia.Driver.default_options ()
  with
  | Error diagnostics ->
      check "associated C backend builds" false;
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
      check "associated C backend builds" true;
      check "associated C backend runs" (status = 0);
      check_string "associated C backend output"
        (String.concat "\n" [ "1"; "1"; "x"; "" ])
        output;
      if status <> 0 then prerr_endline output

let test_checked_associated_types_runtime_dictionaries () =
  let directory = Filename.temp_file "pia-associated-dict" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "associated-dict.pia" in
  let source =
    {pia|from std_io import print


trait Container[T]:
    type Item
    def first(value: Self) -> Self::Item

impl Container[int] for list[int]:
    type Item = int
    def first(value: list[int]) -> int:
        return 1

impl Container[str] for list[str]:
    type Item = str
    def first(value: list[str]) -> str:
        return "x"

def typed_arg[X, T](input: X) -> X::Item where X: Container[T]:
    return first(input)

def caller[X, T](input: X) -> X::Item where X: Container[T]:
    let f = typed_arg
    let g = f
    return g(input)

def main() -> unit:
    print(caller([1]))
    print(caller(["x"]))
|pia}
  in
  match
    Pia.build_source ~source_name ~contents:source
      ~options:Pia.Driver.default_options ()
  with
  | Error diagnostics ->
      check "runtime dictionary C backend builds" false;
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
      check "runtime dictionary C backend builds" true;
      check "runtime dictionary C backend runs" (status = 0);
      check_string "runtime dictionary C backend output"
        (String.concat "\n" [ "1"; "x"; "" ])
        output;
      let generated_c =
        let generated_c_path = artifact ^ ".c" in
        let channel = open_in_bin generated_c_path in
        Fun.protect
          ~finally:(fun () -> close_in_noerr channel)
          (fun () -> really_input_string channel (in_channel_length channel))
      in
      let runtime_text =
        let candidates =
          [
            "runtime/pia_runtime.h";
            "runtime/pia_runtime.c";
            "../../../runtime/pia_runtime.h";
            "../../../runtime/pia_runtime.c";
          ]
        in
        String.concat "\n"
          (List.filter_map
             (fun path ->
               if Sys.file_exists path then
                 let channel = open_in_bin path in
                 Some
                   (Fun.protect
                      ~finally:(fun () -> close_in_noerr channel)
                      (fun () ->
                        really_input_string channel (in_channel_length channel)))
               else None)
             candidates)
      in
      let generated_and_runtime = generated_c ^ runtime_text in
      check "PiaDict dictionary records"
        (string_contains generated_and_runtime "typedef struct PiaDict PiaDict;"
        && string_contains generated_and_runtime "struct PiaDict {");
      check "PiaDict key + rendered type args"
        (string_contains generated_and_runtime "char *key;"
        && string_contains generated_and_runtime "char *rendered_type_args;");
      check "PiaDict concrete dispatch targets"
        (string_contains generated_and_runtime
           "char **concrete_dispatch_targets;"
        && string_contains generated_and_runtime
             "size_t concrete_dispatch_count;");
      check "PiaDict associated type mappings"
        (string_contains generated_and_runtime "char **associated_type_names;"
        && string_contains generated_and_runtime
             "char **associated_type_mappings;");
      check "PiaDict nested dictionaries"
        (string_contains generated_and_runtime "PiaDict **nested;"
        && string_contains generated_and_runtime "size_t nested_count;");
      check "PiaDict concrete dispatch matching keys"
        (string_contains generated_and_runtime "pia_dictionary_has_target"
        && string_contains generated_and_runtime "pia_dictionary_key_is");
      check "PiaDict rendered type args matching key"
        (string_contains generated_and_runtime
           "pia_dictionary_rendered_type_args_is"
        && string_contains generated_and_runtime
             "pia_dictionary_set_rendered_type_args");
      check "PiaDict rendered type args int"
        (string_contains generated_c "\"[int]\"");
      check "PiaDict rendered type args str"
        (string_contains generated_c "\"[str]\"");
      check "PiaDict associated type Item int"
        (string_contains generated_c "pia_dictionary_add_associated_type"
        && string_contains generated_c "\"Item\", \"int\"");
      check "PiaDict associated type Item str"
        (string_contains generated_c "\"Item\", \"str\"");
      check "PiaDict nested Self::Item"
        (string_contains generated_c "pia_dictionary_add_nested"
        && string_contains generated_c "\"Self::Item\"");
      check "PiaDict X::Item caller dispatch"
        (string_contains generated_c "__trait_dispatch_Container__T__first");
      check "shared PiaDict per type param + trait"
        (string_contains generated_c "__pia_dict_X_Container");
      check "no per-method dictionary forwarding"
        ((not (string_contains generated_c "__pia_dict_X_Container_T_first"))
        && not (string_contains generated_c "__pia_dict_X_Container_T_replace")
        );
      check "shared PiaDict concrete dispatch targets"
        (string_contains generated_c "pia_dictionary_add_target");
      check "shared PiaDict concrete target count"
        (string_contains generated_and_runtime "concrete_dispatch_count");
      check "shared PiaDict rendered type args + assoc + nested + key"
        (string_contains generated_and_runtime "rendered_type_args"
        && string_contains generated_and_runtime "associated_type_mappings"
        && string_contains generated_and_runtime "nested");
      if status <> 0 then prerr_endline output

let test_supertraits () =
  check_ok "supertrait impls with propagation check"
    {pia|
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

def get_size[T](value: T) -> int where T: Sized:
    return size(value)

def get_size_via_named[T](value: T) -> int where T: Named:
    return size(value)
|pia};
  check_ok "parameterized supertrait propagation checks"
    {pia|
trait Source[T]:
    def first(value: Self) -> T

trait NamedSource[T] extends Source[T]:
    def label(value: Self) -> str

impl Source[int] for list[int]:
    def first(value: list[int]) -> int:
        return 7

impl NamedSource[int] for list[int]:
    def label(value: list[int]) -> str:
        return "nums"

def get_first_named[T, X](value: X) -> T where X: NamedSource[T]:
    return first(value)
|pia};
  expect_error "subtrait impl without supertrait impl is rejected"
    "E_TRAIT_IMPL_MISSING_SUPERTRAIT"
    {pia|
trait Sized:
    def size(value: Self) -> int

trait Named extends Sized:
    def name(value: Self) -> str

impl Named for int:
    def name(value: int) -> str:
        return "int"
|pia};
  expect_error "cyclic supertraits are rejected" "E_TRAIT_SUPERTRAIT_CYCLE"
    {pia|
trait A extends B:
    def a(value: Self) -> int

trait B extends A:
    def b(value: Self) -> int
|pia};
  expect_error "unknown supertrait is rejected" "E_TRAIT_UNKNOWN"
    {pia|
trait Sub extends Missing:
    def m(value: Self) -> int
|pia};
  let directory = Filename.temp_file "pia-supertraits" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "supertraits.pia" in
  let source =
    {pia|#[expose(Sized, Named, Source, NamedSource)]
from std_io import print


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

def get_size[T](value: T) -> int where T: Sized:
    return size(value)

def get_size_via_named[T](value: T) -> int where T: Named:
    return size(value)

trait Source[T]:
    def first(value: Self) -> T

trait NamedSource[T] extends Source[T]:
    def label(value: Self) -> str

impl Source[int] for list[int]:
    def first(value: list[int]) -> int:
        return 7

impl NamedSource[int] for list[int]:
    def label(value: list[int]) -> str:
        return "nums"

def get_first_named[T, X](value: X) -> T where X: NamedSource[T]:
    return first(value)

def main() -> unit:
    print(get_size(1))
    print(get_size_via_named(1))
    print(size(1))
    print(name(1))
    print(get_first_named([1, 2]))
    print(label([3]))
|pia}
  in
  match
    Pia.build_source ~source_name ~contents:source
      ~options:Pia.Driver.default_options ()
  with
  | Error diagnostics ->
      check "supertrait dispatch builds" false;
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
      check "supertrait dispatch builds" true;
      check "supertrait dispatch runs" (status = 0);
      check_string "supertrait dispatch output"
        (String.concat "\n" [ "42"; "42"; "42"; "int"; "7"; "nums"; "" ])
        output;
      if status <> 0 then prerr_endline output;
  let constrained_name =
    Filename.concat directory "constrained_methods.pia"
  in
  let constrained_source =
    {pia|from std_io import print


trait Converter:
    def convert[U: Ordered](value: Self, src: U) -> U
    def describe(value: Self) -> str

impl Converter for int:
    def convert[U: Ordered](value: int, src: U) -> U:
        return src
    def describe(value: int) -> str:
        return "int"

trait Echo:
    def echo[T: Show](value: Self, item: T) -> str:
        return to_str(item)
    def label(value: Self) -> str:
        return "echo-label"

impl Echo for str:
    def label(value: str) -> str:
        return "echoer"

def via_convert[U: Ordered](src: U) -> U:
    return convert(1, src)

def main() -> unit:
    print(convert(1, "hello"))
    print(convert(1, 42))
    print(convert(1, 2.5))
    print(describe(1))
    print(echo("x", 42))
    print(echo("x", "hi"))
    print(label("x"))
    print(via_convert(7))
|pia}
  in
  (match
     Pia.build_source ~source_name:constrained_name
       ~contents:constrained_source
       ~options:Pia.Driver.default_options ()
   with
  | Error diagnostics ->
      check "constrained generic trait methods build" false;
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
      check_string "constrained generic trait methods output"
        (String.concat "\n"
           [ "hello"; "42"; "2.5"; "int"; "42"; "hi"; "echoer"; "7"; "" ])
        output;
      check "constrained generic trait methods run" (status = 0);
      if status <> 0 then prerr_endline output;
      Sys.remove artifact);
  expect_error "impl constraints must match trait method constraints"
    "E_TRAIT_METHOD"
    {pia|
trait Converter:
    def convert[U: Ordered](value: Self, src: U) -> U

impl Converter for int:
    def convert[U](value: int, src: U) -> U:
        return src
|pia};
      (match
         Pia.contract_source ~source_name ~contents:source
           ~options:Pia.Driver.default_options ()
       with
      | Error _ -> check "supertrait contract renders supertraits" false
      | Ok rendered ->
          check "supertrait contract renders supertraits"
            (string_contains rendered
               "\"supertraits\":[{\"name\":\"supertraits::Sized\""
             && string_contains rendered
                  "\"supertraits\":[{\"name\":\"supertraits::Source\",\"type_args\":[\"T\"]}]"))

let test_trait_coherence () =
  let directory = Filename.temp_file "pia-coherence" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let write_text path contents =
    let channel = open_out_bin path in
    Fun.protect
      ~finally:(fun () -> close_out_noerr channel)
      (fun () -> output_string channel contents)
  in
  let a_path = Filename.concat directory "a.pia" in
  let a_source =
    {pia|
#[expose(Render)]

trait Render:
    def render(value: Self) -> str

impl Render for int:
    def render(value: int) -> str:
        return "int!"
|pia}
  in
  let b_path = Filename.concat directory "b.pia" in
  let b_source =
    {pia|
#[expose(render_str)]

from a import Render

impl Render for str:
    def render(value: str) -> str:
        return "str:" + value

def render_str(value: str) -> str:
    return render(value)
|pia}
  in
  let duplicate_b_source =
    {pia|
#[expose(Render)]

from a import Render

impl Render for int:
    def render(value: int) -> str:
        return "b"
|pia}
  in
  let main_path = Filename.concat directory "main.pia" in
  let has_code code diagnostics =
    List.exists
      (fun diagnostic -> diagnostic.Diagnostic.code = code)
      diagnostics
  in
  write_text a_path a_source;
  write_text b_path duplicate_b_source;
  write_text main_path
    "from b import Render\n\ndef main() -> unit:\n    let _ = render(1)\n";
  let check_file label path =
    let contents =
      let channel = open_in_bin path in
      Fun.protect
        ~finally:(fun () -> close_in_noerr channel)
        (fun () -> really_input_string channel (in_channel_length channel))
    in
    match
      Pia.check_source ~source_name:path ~contents
        ~options:Pia.Driver.default_options ()
    with
    | Ok () -> check label true
    | Error diagnostics ->
        check label false;
        prerr_endline (Diagnostic.render_all diagnostics)
  in
  let check_file_code label code path =
    let contents =
      let channel = open_in_bin path in
      Fun.protect
        ~finally:(fun () -> close_in_noerr channel)
        (fun () -> really_input_string channel (in_channel_length channel))
    in
    match
      Pia.check_source ~source_name:path ~contents
        ~options:Pia.Driver.default_options ()
    with
    | Ok () -> check label false
    | Error diagnostics -> check label (has_code code diagnostics)
  in
  (* Duplicate impl for the same trait+target across modules. *)
  check_file_code "coherence: duplicate impl across modules rejected"
    "E_TRAIT_IMPL_DUPLICATE" main_path;
  (* Legitimate cross-module impl for a different target. *)
  write_text b_path b_source;
  write_text main_path
    {pia|
#[expose(main)]
from std_io import print
from a import Render
from b import render_str

def main() -> unit:
    print(render(1))
    print(render_str("x"))
|pia};
  check_file "coherence: cross-module impl for new target checks" main_path;
  (match
     Pia.build_source ~source_name:main_path
       ~contents:
         (let channel = open_in_bin main_path in
          Fun.protect
            ~finally:(fun () -> close_in_noerr channel)
            (fun () ->
              really_input_string channel (in_channel_length channel)))
       ~options:Pia.Driver.default_options ()
   with
  | Error diagnostics ->
      check "coherence: cross-module impl runs" false;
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
      check_string "coherence: cross-module impl output" "int!\nstr:x\n" output;
      check "coherence: cross-module impl runs" (status = 0);
      Sys.remove artifact);
  (* Duplicate against a contract-loaded impl. *)
  let object_options =
    { Pia.Driver.default_options with Pia__Check_session.emit_object = true }
  in
  (match
     Pia.build_source ~source_name:a_path ~contents:a_source
       ~options:object_options ()
   with
  | Error _ -> check "coherence: contract duplicate setup builds object" false
  | Ok _artifact -> (
      write_text (Filename.concat directory "a.piai")
        (match
           Pia.contract_source ~source_name:a_path ~contents:a_source
             ~options:Pia.Driver.default_options ()
         with
        | Ok rendered -> rendered
        | Error _ -> "");
      Sys.remove a_path;
      let main2_path = Filename.concat directory "main2.pia" in
      write_text main2_path
        {pia|
from a import Render

impl Render for int:
    def render(value: int) -> str:
        return "local"

def main() -> unit:
    let _ = render(1)
|pia};
      check_file_code
        "coherence: duplicate impl against contract rejected"
        "E_TRAIT_IMPL_DUPLICATE" main2_path))

let test_trait_method_defaults () =
  expect_error "required trait method without default must be implemented"
    "E_TRAIT_METHOD_MISSING"
    {pia|
trait Greeter:
    def greet(value: Self) -> str:
        return "hello"
    def name(value: Self) -> str

impl Greeter for int:
    def greet(value: int) -> str:
        return "hi"
|pia};
  let directory = Filename.temp_file "pia-trait-defaults" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "defaults.pia" in
  let source =
    {pia|from std_io import print


trait Greeter:
    def greet(value: Self) -> str:
        let renamed: Self = value
        return "hello " + name(renamed)
    def name(value: Self) -> str

trait Describer[T]:
    def describe(value: Self) -> str:
        return to_str(value)
    def label(value: Self) -> str

impl Greeter for int:
    def name(value: int) -> str:
        return "int"

impl Describer[int] for int:
    def label(value: int) -> str:
        return "the int"

def main() -> unit:
    print(greet(1))
    print(name(1))
    print(describe(42))
    print(label(42))
|pia}
  in
  match
    Pia.build_source ~source_name ~contents:source
      ~options:Pia.Driver.default_options ()
  with
  | Error diagnostics ->
      check "trait defaults build" false;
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
      check_string "trait defaults output"
        (String.concat "\n" [ "hello int"; "int"; "42"; "the int"; "" ])
        output;
      check "trait defaults run" (status = 0);
      if status <> 0 then prerr_endline output;
      Sys.remove artifact;
      (match
         Pia.contract_source ~source_name ~contents:
           {pia|
#[expose(Greeter)]

trait Greeter:
    def greet(value: Self) -> str:
        return "hello from default"
    def name(value: Self) -> str

impl Greeter for int:
    def name(value: int) -> str:
        return "int"
|pia}
           ~options:Pia.Driver.default_options ()
       with
      | Error _ -> check "trait default contract renders body" false
      | Ok rendered ->
          check "trait default contract renders body"
            (string_contains rendered "\"has_default_body\":true"
            && string_contains rendered "hello from default"
            && string_contains rendered "\"has_default_body\":false"))

let test_associated_type_defaults () =
  let directory = Filename.temp_file "pia-assoc-defaults" ".pia" in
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
  let run_program label source_name source expected =
    match
      Pia.build_source ~source_name ~contents:source
        ~options:Pia.Driver.default_options ()
    with
    | Error diagnostics ->
        check label false;
        prerr_endline (Diagnostic.render_all diagnostics)
    | Ok artifact ->
        let log_path = artifact ^ ".test.log" in
        let status =
          Sys.command
            (Filename.quote artifact ^ " > " ^ Filename.quote log_path
            ^ " 2>&1")
        in
        let output = read_text log_path in
        check_string label expected output;
        check (label ^ " runs") (status = 0);
        Sys.remove artifact
  in
  let source_name = Filename.concat directory "main.pia" in
  run_program "associated defaults dispatch output" source_name
    {pia|from std_io import print


trait Container[T]:
    type Item = T
    def first(value: Self) -> Self::Item

trait Box:
    type Content = Self
    def get(value: Self) -> Self::Content

impl Container[int] for list[int]:
    def first(value: list[int]) -> int:
        return value[0]

impl Box for int:
    def get(value: int) -> int:
        return value + 1

def first_item[X](input: X) -> X::Item where X: Container[int]:
    return first(input)

def get_box[X](input: X) -> X::Content where X: Box:
    return get(input)

def main() -> unit:
    print(first_item([7, 8]))
    print(first([9]))
    print(get_box(41))
    print(get(1))
|pia}
    "7\n9\n42\n2\n";
  let dep_path = Filename.concat directory "dep.pia" in
  let dep_source =
    {pia|
#[expose(Container, first_item)]

trait Container[T]:
    type Item = T
    def first(value: Self) -> Self::Item

impl Container[int] for list[int]:
    def first(value: list[int]) -> int:
        return value[0]

def first_item[X](input: X) -> X::Item where X: Container[int]:
    return first(input)
|pia}
  in
  write_text dep_path dep_source;
  let object_options =
    { Pia.Driver.default_options with Pia__Check_session.emit_object = true }
  in
  (match
     Pia.build_source ~source_name:dep_path ~contents:dep_source
       ~options:object_options ()
   with
  | Error diagnostics ->
      check "associated defaults contract object builds" false;
      prerr_endline (Diagnostic.render_all diagnostics)
  | Ok _artifact -> (
      write_text (Filename.concat directory "dep.piai")
        (match
           Pia.contract_source ~source_name:dep_path ~contents:dep_source
             ~options:Pia.Driver.default_options ()
         with
        | Ok rendered -> rendered
        | Error _ -> "");
      Sys.remove dep_path;
      let main_path = Filename.concat directory "main2.pia" in
      let main_source =
        {pia|
#[expose(main)]
from std_io import print
from dep import first_item

def main() -> unit:
    print(first_item([5, 6]))
|pia}
      in
      write_text main_path main_source;
      run_program "associated defaults contract output" main_path main_source
        "5\n"))

let test_generic_trait_methods () =
  expect_error "generic method type parameters must match the trait"
    "E_TRAIT_METHOD"
    {pia|
trait Converter:
    def convert[U](value: Self, src: U) -> U

impl Converter for int:
    def convert[V](value: int, src: int) -> int:
        return src
|pia};
  let directory = Filename.temp_file "pia-generic-methods" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "generic_methods.pia" in
  let source =
    {pia|from std_io import print


trait Converter:
    def convert[U](value: Self, src: U) -> U
    def describe(value: Self) -> str

impl Converter for int:
    def convert[U](value: int, src: U) -> U:
        return src
    def describe(value: int) -> str:
        return "int"

trait Echo:
    def echo[T](value: Self, item: T) -> T:
        return item
    def label(value: Self) -> str

impl Echo for str:
    def label(value: str) -> str:
        return "echoer"

def main() -> unit:
    print(convert(1, "hello"))
    print(convert(1, 42))
    print(convert(1, [1, 2]))
    print(describe(1))
    print(echo("x", 42))
    print(echo("x", "hi"))
    print(label("x"))
|pia}
  in
  match
    Pia.build_source ~source_name ~contents:source
      ~options:Pia.Driver.default_options ()
  with
  | Error diagnostics ->
      check "generic trait methods build" false;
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
      check_string "generic trait methods output"
        (String.concat "\n"
           [ "hello"; "42"; "[1, 2]"; "int"; "42"; "hi"; "echoer"; "" ])
        output;
      check "generic trait methods run" (status = 0);
      if status <> 0 then prerr_endline output;
      Sys.remove artifact;
      (match
         Pia.contract_source ~source_name ~contents:
           {pia|
#[expose(Converter)]

trait Converter:
    def convert[U](value: Self, src: U) -> U

impl Converter for int:
    def convert[U](value: int, src: U) -> U:
        return src
|pia}
           ~options:Pia.Driver.default_options ()
       with
      | Error _ -> check "generic method contract renders type params" false
      | Ok rendered ->
          check "generic method contract renders type params"
            (string_contains rendered
               "\"name\":\"convert\",\"type_params\":[\"U\"]"))

let test_generic_associated_types () =
  expect_error "bogus Self projection is rejected" "E_TYPE_UNKNOWN"
    {pia|
trait Container[T]:
    type Item[U]
    def get[U](value: Self, key: U) -> Self::Bogus[U]
|pia};
  let directory = Filename.temp_file "pia-gats" ".pia" in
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
  let run_program label source_name source expected =
    match
      Pia.build_source ~source_name ~contents:source
        ~options:Pia.Driver.default_options ()
    with
    | Error diagnostics ->
        check label false;
        prerr_endline (Diagnostic.render_all diagnostics)
    | Ok artifact ->
        let log_path = artifact ^ ".test.log" in
        let status =
          Sys.command
            (Filename.quote artifact ^ " > " ^ Filename.quote log_path
            ^ " 2>&1")
        in
        let output = read_text log_path in
        check_string label expected output;
        check (label ^ " runs") (status = 0);
        Sys.remove artifact
  in
  let source_name = Filename.concat directory "gats.pia" in
  run_program "generic associated types output" source_name
    {pia|from std_io import print


trait Container[T]:
    type Item[U]
    def get[U](value: Self, key: U) -> Self::Item[U]

impl Container[int] for list[int]:
    type Item[U] = list[U]
    def get[U](value: list[int], key: U) -> list[U]:
        return [key, key]

trait Wrap[T]:
    type Boxed[U] = list[U]
    def wrap[U](value: Self, key: U) -> Self::Boxed[U]

impl Wrap[int] for list[int]:
    def wrap[U](value: list[int], key: U) -> list[U]:
        return [key]

def wrap_all[X](input: X, key: str) -> X::Item[str] where X: Container[int]:
    return get(input, key)

def main() -> unit:
    print(wrap_all([1, 2], "k"))
    print(get([9], "z"))
    print(wrap([1], 42))
|pia}
    "[k, k]\n[z, z]\n[42]\n";
  let dep_path = Filename.concat directory "dep.pia" in
  let dep_source =
    {pia|
#[expose(Container, get_first)]

trait Container[T]:
    type Item[U]
    def get[U](value: Self, key: U) -> Self::Item[U]

impl Container[int] for list[int]:
    type Item[U] = list[U]
    def get[U](value: list[int], key: U) -> list[U]:
        return [key, key]

def get_first[X](input: X, key: str) -> X::Item[str] where X: Container[int]:
    return get(input, key)
|pia}
  in
  write_text dep_path dep_source;
  let object_options =
    { Pia.Driver.default_options with Pia__Check_session.emit_object = true }
  in
  (match
     Pia.build_source ~source_name:dep_path ~contents:dep_source
       ~options:object_options ()
   with
  | Error diagnostics ->
      check "generic associated contract object builds" false;
      prerr_endline (Diagnostic.render_all diagnostics)
  | Ok _artifact -> (
      write_text (Filename.concat directory "dep.piai")
        (match
           Pia.contract_source ~source_name:dep_path ~contents:dep_source
             ~options:Pia.Driver.default_options ()
         with
        | Ok rendered -> rendered
        | Error _ -> "");
      Sys.remove dep_path;
      let main_path = Filename.concat directory "main.pia" in
      let main_source =
        {pia|
#[expose(main)]
from std_io import print
from dep import get_first

def main() -> unit:
    print(get_first([1, 2], "k"))
|pia}
      in
      write_text main_path main_source;
      run_program "generic associated contract output" main_path main_source
        "[k, k]\n"))

let test_trait_specialization () =
  check_ok "generic impl plus specialized impl typecheck"
    {pia|
record Box[T]:
    value: T

trait Render:
    def render(value: Self) -> str

impl[T] Render for Box[T]:
    def render(value: Self) -> str:
        return "generic"

impl Render for Box[int]:
    def render(value: Self) -> str:
        return "int"
|pia};
  check_ok "generic supertrait impl covers specialized subtrait impl"
    {pia|
record Box[T]:
    value: T

trait Sized:
    def size(value: Self) -> int

trait Named extends Sized:
    def name(value: Self) -> str

impl[T] Sized for Box[T]:
    def size(value: Self) -> int:
        return 1

impl Named for Box[int]:
    def name(value: Self) -> str:
        return "box"
|pia};
  expect_error "equally specific overlapping impls are ambiguous"
    "E_TRAIT_IMPL_AMBIGUOUS"
    {pia|
record Pair[A, B]:
    first: A
    second: B

trait Pick:
    def pick(value: Self) -> str

impl[T] Pick for Pair[T, int]:
    def pick(value: Self) -> str:
        return "left"

impl[U] Pick for Pair[int, U]:
    def pick(value: Self) -> str:
        return "right"

def main() -> unit:
    let _ = pick(Pair(first=1, second=2))
|pia};
  expect_error "alpha-equivalent generic impls are duplicates"
    "E_TRAIT_IMPL_DUPLICATE"
    {pia|
record Box[T]:
    value: T

trait Render[T]:
    def render(value: Self) -> str

impl[T] Render[T] for Box[T]:
    def render(value: Self) -> str:
        return "a"

impl[U] Render[U] for Box[U]:
    def render(value: Self) -> str:
        return "b"
|pia};
  expect_error "concrete supertrait impl does not cover generic subtrait impl"
    "E_TRAIT_IMPL_MISSING_SUPERTRAIT"
    {pia|
record Box[T]:
    value: T

trait Sized:
    def size(value: Self) -> int

trait Named extends Sized:
    def name(value: Self) -> str

impl Sized for Box[int]:
    def size(value: Self) -> int:
        return 1

impl[T] Named for Box[T]:
    def name(value: Self) -> str:
        return "box"
|pia};
  check_ok "impl bracket and where constraints apply at selection"
    {pia|
record Box[T]:
    value: T

trait Render:
    def render(value: Self) -> str

impl[T: Show] Render for Box[T]:
    def render(value: Self) -> str:
        return "show-box"

|pia};
  check_ok "impl where constraint applies at selection"
    {pia|
record Box[T]:
    value: T

trait Render:
    def render(value: Self) -> str

impl[T] Render for Box[T] where T: Eq:
    def render(value: Self) -> str:
        return "eq-box"
|pia};
  expect_error "no applicable impl for constrained-out type" "E_TYPE_CONSTRAINT"
    {pia|
from std_io import print

record Box[T]:
    value: T

trait Render:
    def render(value: Self) -> str

impl[T: Show] Render for Box[T]:
    def render(value: Self) -> str:
        return "show-box"

def main() -> unit:
    let f = fn(x: int) -> int: return x
    print(render(Box(value=f)))
|pia};
  expect_error "impl body cannot use declared constraint" "E_TYPE_CONSTRAINT"
    {pia|
record Box[T]:
    value: T

trait Render:
    def render(value: Self) -> str

impl[T: Show] Render for Box[T]:
    def render(value: Self) -> str:
        return to_str(value.value)
|pia};
  check_ok "impl lifetime bounds typecheck"
    {pia|
record Box['a, T]:
    value: T

trait Render:
    def render(value: Self) -> str

impl['a: 'b, 'b, T] Render for Box['a, T]:
    def render(value: Self) -> str:
        return "lt-box"
|pia};
  check_ok "impl lifetime bound where form typechecks"
    {pia|
record Box['a, T]:
    value: T

trait Render:
    def render(value: Self) -> str

impl['a, 'b, T] Render for Box['a, T] where 'a: 'b:
    def render(value: Self) -> str:
        return "lt-box"
|pia};
  expect_error "impl lifetime with type constraint rejected" "E_BORROW"
    {pia|
record Box[T]:
    value: T

trait Render:
    def render(value: Self) -> str

impl['a: Show, T] Render for Box[T]:
    def render(value: Self) -> str:
        return "x"
|pia};
  expect_error "impl lifetime bound where type constraint rejected"
    "E_BORROW"
    {pia|
record Box['a, T]:
    value: T

trait Render:
    def render(value: Self) -> str

impl['a, T] Render for Box['a, T] where 'a: Show:
    def render(value: Self) -> str:
        return "x"
|pia};
  expect_error "impl lifetime bound unknown lifetime rejected" "E_BORROW"
    {pia|
record Box['a, T]:
    value: T

trait Render:
    def render(value: Self) -> str

impl['a: 'zzz, T] Render for Box['a, T]:
    def render(value: Self) -> str:
        return "x"
|pia};
  expect_error "impl duplicate lifetime rejected" "E_BORROW"
    {pia|
record Box['a, T]:
    value: T

trait Render:
    def render(value: Self) -> str

impl['a, 'a, T] Render for Box['a, T]:
    def render(value: Self) -> str:
        return "x"
|pia};
  expect_error "generic caller without Show cannot use constrained impl"
    "E_TYPE_CONSTRAINT"
    {pia|
from std_io import print

record Box['a, T]:
    value: T

trait Render:
    def render(value: Self) -> str

impl['a, T: Show] Render for Box['a, T]:
    def render(value: Self) -> str:
        return "lt-show"

def f['a, T](box: Box['a, T]) -> str:
    return render(box)

def main() -> unit:
    print(f(Box(value=1)))
|pia};
  check_ok "generic caller with Show can use constrained impl"
    {pia|
from std_io import print

record Box['a, T]:
    value: T

trait Render:
    def render(value: Self) -> str

impl['a, T: Show] Render for Box['a, T]:
    def render(value: Self) -> str:
        return "lt-show"

def f['a, T: Show](box: Box['a, T]) -> str:
    return render(box)

def main() -> unit:
    print(f(Box(value=1)))
|pia};
  (match
     Pia.contract_source ~source_name:"test.pia" ~contents:
       {pia|
#[expose(Box, Render)]

record Box['a, T]:
    value: T

trait Render:
    def render(value: Self) -> str

impl['a: 'b, 'b, T: Show] Render for Box['a, T]:
    def render(value: Self) -> str:
        return "lt-box"
|pia}
       ~options:Pia.Driver.default_options ()
   with
   | Error _ -> check "contract renders impl lifetime bounds" false
   | Ok rendered ->
       check "contract renders impl lifetime bounds"
         (string_contains rendered
            "\"lifetime_bounds\":[{\"from\":\"'a\",\"to\":\"'b\"}]"
         && string_contains rendered
              "\"lifetime_params\":[\"'a\",\"'b\"]"));
  check_ok "trait method lifetime bounds shorten at dispatch"
    {pia|
record Token:
    raw: int

trait Shorten2:
    def shorten['long: 'short, 'short](value: Self, r: &'long Token) -> &'short Token

impl Shorten2 for Token:
    def shorten['long: 'short, 'short](value: Self, r: &'long Token) -> &'short Token:
        return r

def use_it['long: 'short, 'short](t: Token) -> int:
    let r = &'long t
    let s = shorten(t, r)
    return s.raw
|pia};
  check_ok "trait method lifetime where-form bounds typecheck"
    {pia|
record Token:
    raw: int

trait Shorten2:
    def shorten['long, 'short](value: Self, r: &'long Token) -> &'short Token where 'long: 'short

impl Shorten2 for Token:
    def shorten['long, 'short](value: Self, r: &'long Token) -> &'short Token where 'long: 'short:
        return r
|pia};
  expect_error "impl omitting trait method lifetime bound" "E_TRAIT_METHOD"
    {pia|
record Token:
    raw: int

trait Shorten2:
    def shorten['long: 'short, 'short](value: Self, r: &'long Token) -> &'short Token

impl Shorten2 for Token:
    def shorten['long, 'short](value: Self, r: &'long Token) -> &'short Token:
        return r
|pia};
  check_ok "trait method signature lifetime inference"
    {pia|
record Token:
    raw: int

trait Shorten2:
    def shorten(value: Self, r: &'long Token) -> &'short Token where 'long: 'short

impl Shorten2 for Token:
    def shorten(value: Self, r: &'long Token) -> &'short Token where 'long: 'short:
        return r

def use_it['long: 'short, 'short](t: Token) -> int:
    let r = &'long t
    let s = shorten(t, r)
    return s.raw
|pia};
  check_ok "impl method body lifetime inference matches trait binder"
    {pia|
record Token:
    raw: int

trait Reader:
    def read['a](value: Self, t: Token) -> int

impl Reader for Token:
    def read(value: Self, t: Token) -> int:
        let r = &'a t
        return r.raw
|pia};
  check_ok "trait default body lifetime inference"
    {pia|
record Token:
    raw: int

trait Reader:
    def read(value: Self, t: Token) -> int:
        let r = &'a t
        return r.raw
    def label(value: Self) -> str

impl Reader for Token:
    def label(value: Self) -> str:
        return "tok"
|pia};
  check_ok "impl binder lifetime inference"
    {pia|
record Box['a, T]:
    value: T

trait Render:
    def render(value: Self) -> str

impl Render for Box['a, int]:
    def render(value: Self) -> str:
        return "box"
|pia};
  expect_error "trait method lifetime with type constraint" "E_BORROW"
    {pia|
record Token:
    raw: int

trait Bad:
    def m['a: Show](value: Self, r: &'a Token) -> int
|pia};
  expect_error "duplicate trait method lifetime" "E_BORROW"
    {pia|
record Token:
    raw: int

trait Bad:
    def m['a, 'a](value: Self, r: &'a Token) -> int
|pia};
  (match
     Pia.contract_source ~source_name:"test.pia" ~contents:
       {pia|
#[expose(Token, Shorten2)]

record Token:
    raw: int

trait Shorten2:
    def shorten['long: 'short, 'short](value: Self, r: &'long Token) -> &'short Token
|pia}
       ~options:Pia.Driver.default_options ()
   with
   | Error _ -> check "contract renders trait method lifetime bounds" false
   | Ok rendered ->
       check "contract renders trait method lifetime bounds"
         (string_contains rendered
            "\"lifetime_bounds\":[{\"from\":\"'long\",\"to\":\"'short\"}]"
          && string_contains rendered
               "\"lifetime_params\":[\"'long\",\"'short\"]"));
  let directory = Filename.temp_file "pia-specialization" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "specialization.pia" in
  let source =
    {pia|from std_io import print


record Box[T]:
    value: T

trait Render:
    def render(value: Self) -> str

impl[T] Render for Box[T]:
    def render(value: Self) -> str:
        return "generic-box"

impl Render for Box[int]:
    def render(value: Self) -> str:
        return "int-box"

trait RenderOf[T]:
    def render_of(value: Self) -> str

impl[T] RenderOf[T] for Box[T]:
    def render_of(value: Self) -> str:
        return "generic-of"

impl RenderOf[int] for Box[int]:
    def render_of(value: Self) -> str:
        return "int-of"

record LtBox['a, T]:
    value: T

trait LtRender:
    def lt_render(value: Self) -> str

impl['a: 'b, 'b, T: Show] LtRender for LtBox['a, T]:
    def lt_render(value: Self) -> str:
        return "lt-box"

def show_it[T: Render](value: T) -> str:
    return render(value)

def main() -> unit:
    print(render(Box(value=1)))
    print(render(Box(value="s")))
    print(show_it(Box(value=2)))
    print(show_it(Box(value="x")))
    print(render_of(Box(value=3)))
    print(render_of(Box(value="y")))
    print(lt_render(LtBox(value=4)))
|pia}
  in
  match
    Pia.build_source ~source_name ~contents:source
      ~options:Pia.Driver.default_options ()
  with
  | Error diagnostics ->
      check "trait specialization builds" false;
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
      check_string "trait specialization output"
        (String.concat "\n"
           [
             "int-box";
             "generic-box";
             "int-box";
             "generic-box";
             "int-of";
             "generic-of";
             "lt-box";
             "";
           ])
        output;
      check "trait specialization run" (status = 0);
      if status <> 0 then prerr_endline output;
      Sys.remove artifact

let () =
  Harness.finish [
    test_user_defined_trait_constraints;
    test_user_defined_trait_c_backend;
    test_container_trait_type_arguments;
    test_container_trait_c_backend;
    test_checked_kind_runtime_dictionaries;
    test_checked_associated_types;
    test_checked_associated_types_c_backend;
    test_checked_associated_types_runtime_dictionaries;
    test_supertraits;
    test_trait_coherence;
    test_trait_method_defaults;
    test_associated_type_defaults;
    test_generic_trait_methods;
    test_generic_associated_types;
    test_trait_specialization;
  ]
