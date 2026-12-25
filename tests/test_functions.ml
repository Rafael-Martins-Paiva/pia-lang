module Diagnostic = Pia.Diagnostic
module Source_file = Pia.Source_file
module Span = Pia.Span
open Harness

let snippet_options =
  { Pia.Driver.default_options with Pia__Check_session.strict = false }

let test_closures () =
  check_ok "closure capture shadowing inferred returns"
    {pia|from std_io import print


def apply(transform: int -> int, value: int) -> int:
    return transform(value)

def main() -> unit:
    let mut total = 1
    let add = fn(value: int) -> int:
        total = total + value
        return total
    print(add(1))
    print(total)
    let transform = fn(value: int): value + 1
    print(apply(transform, 2))
    let value = 10
    let shadow = fn(value: int): value + 1
    print(shadow(3))
    print(value)
|pia}

let test_first_class_constructors_builtins () =
  let directory =
    Filename.temp_file "pia-first-class-constructors-builtins" ".pia"
  in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "first_class.pia" in
  let source =
    {pia|from std_io import print


from std_string import trim, starts_with, ends_with, replace, split, join

record Box[T]:
    value: T

enum Choice[T]:
    Empty
    One(T)
    Two(T, T)

exception Payload(int, str)

def main() -> unit:
    let make_box = Box
    print(make_box(1).value)
    let make_one = One
    match make_one("x"):
        case Empty:
            print(0)
        case One(value):
            print(value)
        case Two(_, _):
            print(0)
    let make_two = Two
    match make_two(1, 2):
        case Empty:
            print(0)
        case One(_):
            print(0)
        case Two(left, right):
            print(left + right)
    let make_nullary = Empty
    match make_nullary():
        case Empty:
            print("empty")
        case One(_):
            print("one")
        case Two(_, _):
            print("two")
    let make_some = Some
    match make_some(1):
        case None:
            print(0)
        case Some(value):
            print(value + 1)
    let make_ok = Ok
    match make_ok(1):
        case Ok(value):
            print(value)
        case Err(_):
            print(0)
    let make_err = Err
    match make_err("x"):
        case Ok(_):
            print(0)
        case Err(value):
            print(value)
    let make_exception = Payload
    try:
        raise make_exception(1, "x")
    case Payload(code, message):
        print(code)
        print(message)
    let show = print
    show("shown")
    let stringify = to_str
    print(stringify(1))
    let trim_it = trim
    print(trim_it(" x "))
    let check_prefix = starts_with
    print(check_prefix("hello", "he"))
    let check_suffix = ends_with
    print(check_suffix("hello", "lo"))
    let replace_it = replace
    print(replace_it("a,b", ",", ";"))
    let split_it = split
    print(split_it("a,b", ","))
    let join_it = join
    print(join_it(["a", "b"], ","))
    let stop = assert
    stop(true)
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
      check "first class constructors builtins generated C builds" false;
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
      check "first class constructors builtins generated C builds" true;
      check "first class constructors builtins generated C runs" (status = 0);
      check "first class constructors builtins output"
        (List.for_all
           (fun item -> string_contains output item)
           [
             "1";
             "x";
             "3";
             "empty";
             "2";
             "x";
             "1";
             "shown";
             "x";
             "true";
             "a;b";
             "[a, b]";
             "a,b";
           ]);
      if status <> 0 then prerr_endline output

let test_named_fn_calls () =
  let directory = Filename.temp_file "pia-named-fn-calls" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "named_fn.pia" in
  let source =
    {pia|from std_io import print


def main() -> unit:
    let add = fn(a: int, b: int, c: int): a + b + c
    print(add(a=1, b=2, c=3))
    print(add(c=3, b=2, a=1))
    print(add(1, c=3, b=2))
    print(add(1, b=2, c=3))
    print(add(a=1, 2, c=3))
    print(add(1, a=2, c=3))
    let rec sum = fn(a: int, b: int): a + b
    print(sum(b=2, a=1))
    let shadow = fn(a: int, b: int): a - b
    print(shadow(b=1, a=2))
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
      check "named fn calls generated C builds" false;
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
      check "named fn calls generated C builds" true;
      check "named fn calls generated C runs" (status = 0);
      check_string "named fn calls mixed reorder output"
        (String.concat "\n" [ "6"; "6"; "6"; "6"; "6"; "6"; "3"; "1"; "" ])
        output;
      if status <> 0 then prerr_endline output

let test_named_fn_calls_rejections () =
  let prefix =
    "from std_io import print\n\n\
     def main() -> unit:\n\
    \    let add = fn(a: int, b: int, c: int): a + b + c\n\
    \    print("
  in
  let suffix = ")\n" in
  expect_error "named fn duplicate" "E_TYPE_ARITY"
    (prefix ^ "add(a=1, a=2, b=3, c=4)" ^ suffix);
  expect_error "named fn unknown" "E_TYPE_ARITY"
    (prefix ^ "add(a=1, b=2, c=3, other=4)" ^ suffix);
  expect_error "named fn missing" "E_TYPE_MISMATCH"
    "def main() -> unit:\n\
    \    let add = fn(a: int, b: int, c: int): a + b + c\n\
    \    let x: int = add(a=1, b=2)\n\
    \    unit";
  expect_error "named fn conflict" "E_TYPE_MISMATCH"
    (prefix ^ "add(a=1, b=2, c=\"x\")" ^ suffix);
  expect_error "named fn mixed duplicate positional" "E_TYPE_ARITY"
    (prefix ^ "add(1, a=2, b=3, c=4)" ^ suffix)

let test_named_fn_contract () =
  match
    Pia.contract_source ~source_name:"test.pia"
      ~contents:
        {pia|
#[expose(make)]
def make():
    return fn(a: int, b: int): a + b
|pia}
      ~options:snippet_options ()
  with
  | Ok rendered ->
      check "named fn checked type + contract rendering"
        (string_contains rendered "(a: int, b: int) -> int")
  | Error diagnostics ->
      check "named fn checked type + contract rendering" false;
      prerr_endline (Diagnostic.render_all diagnostics);
      let checked =
        Pia__Check_types.TFunNamed
          ( [
              ("a", Pia__Check_types.TInt, None);
              ("b", Pia__Check_types.TInt, None);
            ],
            Pia__Check_types.TInt )
      in
      let _ = checked in
      ()

let test_named_fn_type_rendering () =
  let checked =
    Pia__Check_types.TFunNamed
      ( [
          ("a", Pia__Check_types.TInt, None); ("b", Pia__Check_types.TInt, None);
        ],
        Pia__Check_types.TInt )
  in
  check_string "named fn type rendering" "(a: int, b: int) -> int"
    (Pia__Check_types.type_name checked)

let test_optional_fn_params () =
  let directory = Filename.temp_file "pia-optional-fn-params" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "optional_fn.pia" in
  let source =
    {pia|from std_io import print


def tap(value: int) -> int:
    print(value)
    return value

def main() -> unit:
    let add = fn(a: int, b: int, c: int = 1): a + b + c
    print(add(1))
    print(add(1, 2))
    print(add(1, 2, 3))
    print(add(1)(2))
    print(add(1)(c=3, b=2))
    print(add(1, c=3)(2))
    print(add(1, c=3)(b=2))
    print(add(a=1)(b=2, c=3))
    print(add(1, 2))
    print(add(1, c=3, b=2))
    print(add(1, b=2, c=3))
    print(add(a=1, b=2, c=3))
    print(add(c=3, b=2, a=1))
    let ordered = fn(a: int, b: int, c: int = 2): a + b + c
    print(ordered(c=tap(3), a=tap(1), b=tap(2)))
    let checked_default = fn(a: int, b: int = tap(5)): a + b
    print(checked_default(1))
    let conflict = fn(a: int, b: int = 1): a + b
    print(conflict(1, b=2))
    let shadow = fn(a: int, b: int = 10): a + b
    let inner = fn(b: int): shadow(1, b=b)
    print(inner(3))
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
      check "optional fn generated C builds" false;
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
      check "optional fn generated C builds" true;
      check "optional fn generated C runs" (status = 0);
      check
        "optional fn named mixed reordered partial checked defaults order \
         shadowing"
        (let lines = String.split_on_char '\n' output in
         let contains line = List.mem line lines in
         List.for_all contains [ "3"; "4"; "5"; "6"; "1"; "2" ]);
      if status <> 0 then prerr_endline output

let test_optional_fn_rejections () =
  let checked name source = expect_error name "E_TYPE_MISMATCH" source in
  checked "optional fn checked default conflict"
    "def main() -> unit:\n\
    \    let f = fn(a: int, b: int = \"x\"): a + b\n\
    \    unit";
  expect_error "optional fn checked default required ordering" "E_TYPE_PARAM"
    "def main() -> unit:\n    let f = fn(a: int = 1, b: int): a + b\n    unit";
  expect_error "optional fn checked default duplicate" "E_TYPE_PARAM"
    "def main() -> unit:\n    let f = fn(a: int, a: int = 1): a\n    unit";
  expect_error "optional fn checked default unknown field" "E_TYPE_ARITY"
    "from std_io import print\n\n\
     def main() -> unit:\n\
    \    let f = fn(a: int, b: int = 1): a + b\n\
    \    print(f(1, other=2))\n\
    \    unit";
  expect_error "optional fn checked default missing" "E_TYPE_MISMATCH"
    "def main() -> unit:\n\
    \    let f = fn(a: int, b: int = 1): a + b\n\
    \    let x: int = f(b=1)\n\
    \    unit";
  expect_error "optional fn checked default conflict" "E_TYPE_MISMATCH"
    "from std_io import print\n\n\
     def main() -> unit:\n\
    \    let f = fn(a: int, b: int = 1): a + b\n\
    \    print(f(1, b=\"x\"))\n\
    \    unit"

let test_optional_fn_contract () =
  match
    Pia.contract_source ~source_name:"test.pia"
      ~contents:
        {pia|
#[expose(make)]
def make():
    return fn(a: int, b: int = 1, c: str = "x"): a + b
|pia}
      ~options:snippet_options ()
  with
  | Ok rendered ->
      check "optional fn checked type + contract rendering"
        (string_contains rendered "a: int"
        && string_contains rendered "b: int =?"
        && string_contains rendered "c: str =?")
  | Error diagnostics ->
      check "optional fn checked type + contract rendering" false;
      prerr_endline (Diagnostic.render_all diagnostics)

let test_partial_application () =
  let directory = Filename.temp_file "pia-partial-application" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "partial.pia" in
  let source =
    {pia|from std_io import print


def tap(value: int) -> int:
    print(value)
    return value

def top_add(a: int, b: int, c: int) -> int:
    return a + b + c

def main() -> unit:
    let add = fn(a: int, b: int, c: int): a + b + c
    let add1 = add(tap(1))
    print("between")
    let add12 = add1(tap(2))
    print("before-final")
    print(add12(tap(3)))
    print(add(1)(2)(3))
    let add_other = add(10)
    print(add_other(1)(1))
    print(add1(3)(4))
    print(top_add(1)(2)(3))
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
      check "partial application generated C builds" false;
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
      check "partial application generated C builds" true;
      check "partial application generated C runs" (status = 0);
      check_string "partial application chaining independence order"
        (String.concat "\n"
           [
             "1";
             "between";
             "2";
             "before-final";
             "3";
             "6";
             "6";
             "12";
             "8";
             "6";
             "";
           ])
        output;
      if status <> 0 then prerr_endline output

let test_closure_c_backend () =
  let directory = Filename.temp_file "pia-closures" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "closures.pia" in
  let source =
    {pia|from std_io import print


def make_counter() -> int -> int:
    let mut count = 0
    return fn(dummy: int) -> int:
        count = count + 1
        return count

def make_adder(value: int) -> int -> int:
    let extra = value + 1
    return fn(amount: int) -> int:
        return value + extra + amount

def main() -> unit:
    let mut total = 10
    let add = fn(value: int) -> int:
        total = total + value
        return total
    print(add(1))
    print(add(2))
    print(total)
    let first = make_counter()
    let second = make_counter()
    print(first(0))
    print(first(0))
    print(second(0))
    print(first(0))
    let add3 = make_adder(2)
    print(add3(3))
    let shadow = fn(value: int): value + 1
    print(shadow(1))
    let rec fact = fn(n: int): n if n <= 1 else n * fact(n - 1)
    print(fact(5))
|pia}
  in
  match
    Pia.build_source ~source_name ~contents:source ~options:snippet_options ()
  with
  | Error diagnostics ->
      check "closure C backend builds" false;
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
      check "closure C backend builds" true;
      check "closure C backend runs" (status = 0);
      check_string "closure C backend output"
        (String.concat "\n"
           [ "11"; "13"; "13"; "1"; "2"; "1"; "3"; "8"; "2"; "120"; "" ])
        output;
      if status <> 0 then prerr_endline output

let test_closure_environment_equality () =
  check_ok "closure environment equality"
    {pia|from std_io import print


def make_counter() -> int -> int:
    let mut count = 0
    return fn(dummy: int) -> int:
        count = count + 1
        return count

def main() -> unit:
    let first = make_counter()
    let second = make_counter()
    let alias = first
    print(first == second)
    print(first == alias)
|pia}

let test_closures_in_generic_functions () =
  check_ok "closures inside generic functions"
    {pia|from std_io import print


def id[T](value: T) -> T:
    let transform = fn(inner: T) -> T:
        return inner
    return transform(value)

def wrap[T](value: T) -> option[T]:
    let make = fn(inner: T) -> option[T]:
        return Some(inner)
    return make(value)

def main() -> unit:
    print(id(1))
    print(id("x"))
    match wrap(3):
        case Some(value):
            print(value)
        case None:
            print(0)
|pia}

let test_nested_modules () =
  check_ok "nested module registration namespacing exposure shadowing"
    {pia|from std_io import print


module Inner:
    #[expose(inc, Public, make)]

    type Number = int

    record Public:
        value: int

    def inc(value: int) -> int:
        return value + 1

    def make(value: int) -> Public:
        return Public(value=value)

    def hidden(value: int) -> int:
        return value - 1

def inc(value: int) -> int:
    return value + 100

def main() -> unit:
    let value = 1
    print(inc(value))
    print(Inner.inc(value))
    print(Inner.inc(value))
    let item: Inner.Public = Inner.make(4)
    print(item.value)
|pia}

let test_nested_module_exposure_rejection () =
  let directory = Filename.temp_file "pia-nested" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let inner_path = Filename.concat directory "inner.pia" in
  let main_path = Filename.concat directory "main.pia" in
  let write_file path contents =
    let channel = open_out_bin path in
    Fun.protect
      ~finally:(fun () -> close_out_noerr channel)
      (fun () -> output_string channel contents)
  in
  write_file inner_path
    {pia|
module Inner:
    #[expose(visible)]
    def visible() -> unit:
        unit
    def hidden() -> unit:
        unit
|pia};
  let check_source source =
    Pia.check_source ~source_name:main_path ~contents:source
      ~options:snippet_options ()
  in
  (match
     check_source
       "from inner.Inner import hidden\n\ndef main() -> unit:\n    hidden()"
   with
  | Error diagnostics ->
      check "nested module private name rejected"
        (List.exists
           (fun reported -> reported.Diagnostic.code = "E_IMPORT_UNEXPOSED")
           diagnostics)
  | Ok () -> check "nested module private name rejected" false);
  match
    check_source
      "from inner.Inner import visible\n\ndef main() -> unit:\n    visible()"
  with
  | Ok () -> check "nested module exposed name accepted" true
  | Error diagnostics ->
      check "nested module exposed name accepted" false;
      prerr_endline (Diagnostic.render_all diagnostics)

let test_nested_module_contract () =
  let source_name = "nested_contract.pia" in
  let contents =
    {pia|
module Inner:
    #[expose(inc, Public, value)]
    type HiddenAlias = int
    record Public:
        value: int
        hidden: int
    value = 1
    def inc(value: int) -> int:
        return value + hidden_helper(value)
    def hidden_helper(value: int) -> int:
        return value
|pia}
  in
  let checked =
    match
      Pia__Loader.check_source_stage ~source_name ~contents
        ~options:
          {
            Pia__Check_session.release = false;
            strict = false;
            unseal = [];
            no_expose_all = false;
            emit_object = false;
            trust_roots = [];
            trust_revocations = [];
            sign_key_path = None;
            cache_enabled = false;
            cache_dir = None;
            debug_hooks = false;
            extra_c_files = [];
          }
    with
    | Ok checked -> checked
    | Error _ -> failwith "check_source_stage failed"
  in
  match
    List.find_opt
      (fun (module_ : Pia__Checker.checked_module) ->
        module_.checked_module_name = "nested_contract::Inner")
      checked.modules
  with
  | None ->
      check "nested module contract generated" false;
      prerr_endline "nested module not found"
  | Some nested ->
      let rendered =
        Pia__Contract.generate ~registry:checked.registry
          ~checked_modules:checked.modules nested
      in
      check "nested module contract generated" true;
      check "nested module contract names"
        (string_contains rendered "\"name\":\"inc\""
        && string_contains rendered "\"name\":\"Public\"");
      check "nested module contract origin"
        (string_contains rendered source_name);
      check "nested module contract excludes hidden"
        ((not (string_contains rendered "hidden_helper"))
        && not (string_contains rendered "HiddenAlias"));
      check "nested module contract fields"
        (string_contains rendered "\"name\":\"value\"");
      let rendered_again =
        Pia__Contract.generate ~registry:checked.registry
          ~checked_modules:checked.modules nested
      in
      check "nested module contract reproducible" (rendered = rendered_again)

let test_nested_module_c_backend () =
  let directory = Filename.temp_file "pia-nested-c" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let source_name = Filename.concat directory "nested.pia" in
  let source =
    {pia|from std_io import print


module Inner:
    #[expose(Public, Shape, Empty, One, value, inc, id, Problem, render, Deep)]

    record Public:
        value: int

    enum Shape:
        Empty
        One(int)

    value = 5

    def inc(value: int) -> int:
        return value + 1

    def id[T](value: T) -> T:
        return value

    def render(shape: Shape) -> int:
        match shape:
            case Empty | One(_):
                return 1
            case _:
                return 0

    exception Problem(str)

    module Deep:
        #[expose(add)]
        def add(left: int, right: int) -> int:
            return inc(left) + right

def main() -> unit:
    let item: Inner.Public = Inner.Public(value=3)
    let mut changed = item
    changed.value = Inner.inc(changed.value)
    print(Inner.value + Inner.inc(1))
    print(changed.value)
    print(Inner.id("x"))
    print(Inner.id(2))
    print(Inner.render(Inner.One(1)))
    print(Inner.Deep.add(1, 2))
    match Inner.Empty:
        case Inner.Empty:
            print("empty")
        case Inner.One(value):
            print(value)
        case _:
            print(0)
    let output = try:
        raise Inner.Problem("x")
    case Inner.Problem(message):
        message
    case _:
        "no"
    print(output)
    let inc = fn(value: int): value + 100
    print(inc(1))
    print(Inner.inc(1))
|pia}
  in
  match
    Pia.build_source ~source_name ~contents:source ~options:snippet_options ()
  with
  | Error diagnostics ->
      check "nested module C backend builds" false;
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
      check "nested module C backend builds" true;
      check "nested module C backend runs" (status = 0);
      check_string "nested module C backend output"
        (String.concat "\n"
           [ "7"; "4"; "x"; "2"; "1"; "4"; "empty"; "x"; "101"; "2"; "" ])
        output;
      if status <> 0 then prerr_endline output

let test_module_folders () =
  let directory = Filename.temp_file "pia-module-folders" ".pia" in
  Sys.remove directory;
  Sys.mkdir directory 0o700;
  let write_file path contents =
    let channel = open_out_bin path in
    Fun.protect
      ~finally:(fun () -> close_out_noerr channel)
      (fun () -> output_string channel contents)
  in
  let mkdir_at base name = Sys.mkdir (Filename.concat base name) 0o700 in
  let src = Filename.concat directory "src" in
  mkdir_at directory "src";
  mkdir_at src "auth";
  mkdir_at src "billing";
  write_file
    (Filename.concat directory "pia.toml")
    "[package]\nname = \"folders\"\nversion = \"0.1.0\"\nsrc = \"src\"\n";
  write_file
    (Filename.concat directory "pia.lock")
    "{\"version\":1,\"dependencies\":[]}\n";
  write_file
    (Filename.concat (Filename.concat src "billing") "invoice.pia")
    {pia|#[expose(charge, Config)]

record Config:
    host: str
    port: int = 443

def charge(x: int) -> int:
    return x + 1
|pia};
  write_file
    (Filename.concat (Filename.concat src "auth") "helper.pia")
    {pia|#[expose(help)]

def help(x: int) -> int:
    return x * 2
|pia};
  write_file
    (Filename.concat (Filename.concat src "auth") "users.pia")
    {pia|#[expose(make, Config)]

from billing.invoice import charge, Config
from helper import help

def make(config: Config) -> int:
    return help(charge(config.port))

def secret(x: int) -> int:
    return x
|pia};
  let facade_source =
    {pia|#[expose(make, Config)]

from auth.users import make, Config
|pia}
  in
  let facade_path = Filename.concat src "auth.pia" in
  write_file facade_path facade_source;
  let main_path = Filename.concat src "main.pia" in
  let main_source =
    {pia|from std_io import print
from auth import make, Config

def main() -> unit:
    let config = Config(host="example.com", port=20)
    print(make(config))
|pia}
  in
  write_file main_path main_source;
  let has_code code diagnostics =
    List.exists
      (fun diagnostic -> diagnostic.Diagnostic.code = code)
      diagnostics
  in
  (* Package-root imports (convention + src override), cousin
     billing.invoice from auth.users, and the auth facade all
     resolve; the sibling-by-basename helper import in users.pia
     is the one file-relative fallback and must warn once, at the
     importing file. *)
  (match
     Pia.check_source_with_warnings ~source_name:main_path ~contents:main_source
       ~options:snippet_options ()
   with
  | Ok warnings ->
      check "folder modules: check through facade passes" true;
      let users_path =
        Filename.concat (Filename.concat src "auth") "users.pia"
      in
      check "folder modules: file-relative fallback warns at importer"
        (List.exists
           (fun diagnostic ->
             diagnostic.Diagnostic.code = "W_IMPORT_FILE_RELATIVE"
             && (match diagnostic.Diagnostic.severity with
                | Diagnostic.Warning -> true
                | Diagnostic.Error -> false)
             &&
             match diagnostic.Diagnostic.span with
             | Some span -> span.Span.file = users_path
             | None -> false)
           warnings)
  | Error diagnostics ->
      check "folder modules: check through facade passes" false;
      prerr_endline (Diagnostic.render_all diagnostics));
  (match
     Pia.build_source ~source_name:main_path ~contents:main_source
       ~options:snippet_options ()
   with
  | Error diagnostics ->
      check "folder modules: builds through facade" false;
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
      check "folder modules: runs through facade" (status = 0);
      check_string "folder modules: facade output" "42\n" output);
  (match
     Pia.contract_source ~source_name:facade_path ~contents:facade_source
       ~options:snippet_options ()
   with
  | Error diagnostics ->
      check "folder modules: facade contract renders" false;
      prerr_endline (Diagnostic.render_all diagnostics)
  | Ok rendered ->
      check "folder modules: facade contract has re-exported function"
        (string_contains rendered "\"name\":\"make\"");
      check "folder modules: facade contract has re-exported type"
        (string_contains rendered "\"name\":\"Config\""));
  (* A facade cannot re-export what the origin does not expose. *)
  (match
     Pia.check_source ~source_name:facade_path
       ~contents:"#[expose(secret)]\n\nfrom auth.users import secret\n"
       ~options:snippet_options ()
   with
  | Ok () -> check "folder modules: facade cannot re-export private name" false
  | Error diagnostics ->
      check "folder modules: facade cannot re-export private name"
        (has_code "E_IMPORT_UNEXPOSED" diagnostics));
  (* Convention default: no [package] src means the manifest
     directory itself is the import root. *)
  let plain = Filename.concat directory "plain" in
  mkdir_at directory "plain";
  mkdir_at plain "auth";
  write_file
    (Filename.concat plain "pia.toml")
    "[package]\nname = \"plain\"\nversion = \"0.1.0\"\n";
  write_file
    (Filename.concat plain "pia.lock")
    "{\"version\":1,\"dependencies\":[]}\n";
  write_file
    (Filename.concat (Filename.concat plain "auth") "users.pia")
    {pia|#[expose(make)]

def make(x: int) -> int:
    return x + 1
|pia};
  (match
     Pia.check_source
       ~source_name:(Filename.concat plain "main.pia")
       ~contents:
         "from auth.users import make\n\n\
          def main() -> unit:\n\
         \    let _x = make(1)\n\
         \    unit\n"
       ~options:snippet_options ()
   with
  | Ok () -> check "folder modules: convention default import root" true
  | Error diagnostics ->
      check "folder modules: convention default import root" false;
      prerr_endline (Diagnostic.render_all diagnostics));
  (* The same logical module from a folder file and from a nested
     module in a sibling file is a hard duplicate, not a silent
     take-the-file precedence. *)
  let dup = Filename.temp_file "pia-module-dup" ".pia" in
  Sys.remove dup;
  Sys.mkdir dup 0o700;
  mkdir_at dup "auth";
  write_file
    (Filename.concat dup "auth.pia")
    {pia|#[expose(root_fn)]

def root_fn(x: int) -> int:
    return x

module Users:
    #[expose(add)]
    def add(left: int, right: int) -> int:
        return left + right
|pia};
  write_file
    (Filename.concat (Filename.concat dup "auth") "Users.pia")
    {pia|#[expose(add)]

def add(left: int, right: int) -> int:
    return left + right
|pia};
  (match
     Pia.check_source
       ~source_name:(Filename.concat dup "main.pia")
       ~contents:
         "from auth import root_fn\n\
          from auth.Users import add\n\n\
          def main() -> unit:\n\
         \    let _x = root_fn(1)\n\
         \    let _y = add(1, 2)\n\
         \    unit\n"
       ~options:snippet_options ()
   with
  | Ok () -> check "folder modules: duplicate logical module rejected" false
  | Error diagnostics ->
      check "folder modules: duplicate logical module rejected"
        (has_code "E_IMPORT_DUPLICATE_MODULE" diagnostics));
  (* [package] src escaping the package directory is rejected. *)
  let bad = Filename.concat directory "bad" in
  mkdir_at directory "bad";
  write_file
    (Filename.concat bad "pia.toml")
    "[package]\nname = \"bad\"\nversion = \"0.1.0\"\nsrc = \"../outside\"\n";
  write_file
    (Filename.concat bad "pia.lock")
    "{\"version\":1,\"dependencies\":[]}\n";
  match
    Pia.check_source
      ~source_name:(Filename.concat bad "main.pia")
      ~contents:"def main() -> unit:\n    unit\n" ~options:snippet_options ()
  with
  | Ok () -> check "folder modules: escaping src rejected" false
  | Error diagnostics ->
      check "folder modules: escaping src rejected"
        (has_code "E_LOCK" diagnostics)

let () =
  Harness.finish
    [
      test_closures;
      test_named_fn_calls;
      test_named_fn_calls_rejections;
      test_named_fn_contract;
      test_named_fn_type_rendering;
      test_optional_fn_params;
      test_optional_fn_rejections;
      test_optional_fn_contract;
      test_first_class_constructors_builtins;
      test_partial_application;
      test_closure_c_backend;
      test_closures_in_generic_functions;
      test_closure_environment_equality;
      test_nested_modules;
      test_nested_module_exposure_rejection;
      test_nested_module_contract;
      test_nested_module_c_backend;
      test_module_folders;
    ]
