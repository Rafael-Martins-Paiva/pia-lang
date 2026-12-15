# Pia — perfil verificado implementado

Este documento descreve o que o compilador **realmente verifica e executa**. Os documentos `LANGUAGE`, `FEATURES`, `CHECKING`, `SECURITY`, `MODULES`, `CONTRACT`, `COMPILER`, `GRAMMAR`, `EXAMPLES`, `ERRORS` e `MODULES` permanecem referências mais amplas. Quando houver diferença, este perfil e os testes em `test/test_pia.ml` descrevem o comportamento implementado.

## Pipeline

```text
fonte .pia
  → lexer (spans, INDENT/DEDENT, atributos, comentários, literais)
  → AST
  → registro de módulos/tipos/funções/valores/construtores
  → resolução de nomes + exposição + imports
  → tipos + padrões + capacidades + efeitos + trust + IFC mínimo
  → contrato `.piai` JSON
  → C99 + runtime
  → executável nativo
```

`check`, `contract`, `build`, `run`, `test`, `fmt`, `doc`, `new`, `clean`, `explain`, `repl`, `watch`. `check` para na verificação; `contract` emite contrato; `build` emite + compila; `run` constrói + executa.

### `pia test`

`pia test [file-or-directory]`, directory default `.`. Recursive discovery inclui `*_test.pia`, `*.test.pia`, `test_*.pia`; `_build`, dot directories excluded. Explicit `.pia` file runs regardless name. Discovered/explicit test programs must define checked `main`, output + Pia `raise`/`panic`/`assert`/runtime checks make test fail unless `main` handles Pia `raise`. Build errors + runtime failures reported; failed tests don't stop later tests. Per-test `ok`/`not ok`, aggregate `tests`, `failures`, generated `.exe`, `.exe.c`, `.build.log`, `.test.log` removed. No test_* function discovery, no test block syntax, no per-assertion introspection.

**Snapshots:** `pia test [file-or-directory] --snapshot`, `pia test [file-or-directory] --update-snapshots`. Captured test output snapshot `<name>.snap`. `--snapshot` creates if missing + verifies exact output; `--update-snapshots` overwrites; mismatches fail per-test + aggregate. Runtime + build failures aren't snapshotted; snapshots retained; generated test artifacts still removed. Release + unseal + legacy visibility + no-expose-all options use same parsing as check/build.

## Sintaxe

### Lexical

- comentários `#` até fim de linha; atributos `#[...]`; lexer prioriza `#[`;
- identificadores `_nome`; keywords reservadas; indentação por espaços;
- inteiros decimais com `_`, floats com fração/exponente; inteiros verificados em signed 64-bit (`int64` checker + C `long long`, até `LLONG_MIN`/`LLONG_MAX`); C99 `long long` at least 64-bit;
- strings e bytes com escapes; bytes `b"..."`; `\n`, `\t`, `\r`, `\0`, `\\`, `\"`, `\'`, `\xNN`, `\uNNNN` onde aplicável;
- f-strings `f"..."`, `{expressão}`, `{{`, `}}`; `...` placeholders;
- parênteses/colchetes/chaves permitem quebras de linha; `unit`.

### Atributos

Módulo:

```text
#[expose(name, Type, Constructor)]
#[expose(all)] / #[expose(*)]   exige confirmação; rejeitado em release; policy pode banir
#[cap(fs, stdio, ...)]
#[effect(pure|io|fs|net|rng|env|stdio|time|fail|async|spawn|unsafe)]
#[trust(signed "key", hash "...", require signed, require signed by "key",
         reject if unsigned, root "key", allow "pattern")]
#[policy(no_expose_all, no_expose_all_in_release, require_trusted_imports,
          no_ambient_capabilities, no_dynamic_eval, no_unchecked_deserialization,
          no_public_secret, no_tenant_leak, explicit_declassify, explicit_unsafe,
          explicit_migration)]
#[confirm(dev_only|legacy|migration)]
```

Função/item:

```text
#[cap(...)]
#[effect(...)]
#[trust(...)]
#[data(secret|public|trusted|untrusted|tenant)]
#[derive(eq|show)]     verificado; não emite implementações adicionais
#[confirm(...)]
```

Atributos, clauses, nomes, capacidades, efeitos e policies desconhecidos são erros. `pure` não combina com outros efeitos. Conflitos de atributos no primeiro item podem ser desambiguados com um item inicial interno; atributos de módulo aparecem no topo.

### Declarações

```python
def name(arg: Type, optional: int = 1) -> Return:
    ...

record Config:
    host: str
    port: int = 443

record Compact(value: int, label: str = "x"): ...

record Box[T]:
    value: T

enum Shape:
    Empty
    One(int)
    Two(int, str)
    Named(value: int, label: str)

enum Choice[T]:
    Empty
    One(T)
    Named(value: T, label: str)

exception PermissionError(str, int)
exception Box[T](value: T, label: str)

name = expression
let local = expression
let local: Type = expression
let mut local = expression
let mut local: Type = expression

from storage import Config
from storage import public_read as read, Config as C
```

### Nested modules

Sintaxe `module Name:` + body indentado; recursive nested `module`. Nomes `Inner`, `Inner.X`, `Inner.Deep`, `Inner.Deep.X`; checker keys `outer::inner`, `outer::inner::x`; generated-C namespacing; local shadowing. Acesso `Inner.inc`, `Inner.Public`, `Inner.value`, `Inner.Empty`, `Inner.Deep.inc`, construction, match, exception, `try`, type `Inner.Public`, `Inner.Deep.T`, generic functions. Scope lexical ancestors inside nested; unqualified + `Inner.X`, `Deep.X`, `Inner.Deep.X`, shadow-aware. **Exposure per module** `#[expose(X, Type, Constructor)]`, `#[expose(all)]`, `#[expose(*)]`, `_` não altera; nested `Inner` own exposed list; parent can list `Deep`; outside only exposed. Private inside nested rejected. Constructor/type/field exposure verified. **Attributes** `#[expose]` inside `module`, or before a non-module item; don't combine duplicate `expose`. **Contract** root `.piai`; nested checked contracts + `Contract.generate`; type dependencies `inner::Type`; reproducible. 

**Imports:** file-based + nested `from Outer.Inner import X`, recursive `from Outer.Inner.Deep import X`, `from Outer.Inner import X as Y`, `from Outer.Inner import X, Y`, aliases. Resolution tries `Outer/Inner.pia`, then `Outer.pia` nested `Inner`, recursively; **existing file-based modules take precedence**; local modules shadow shipped; shipped stdlib `find_stdlib_module` receives raw dotted name. Cyclic + unknown + private rejected. Relative + namespaced. 

Imports são relativos ao arquivo; módulos são arquivos `.pia` ou nested modules; DAG sem ciclos. Construção de record aceita posição/nome, mistura quando ordem permite, defaults, campo desconhecido/duplicado/ausente e tipo. Construção de enum aceita payload posicional; `field=value` quando todos payloads têm nome. `payload_names` na declaração é verificado. Nada não reconhecido é ignorado.

### Expressões e statements

```python
1 1_000 1.5 1e3 true false unit
"str" b"bytes" f"x={x}"
[a, b] (a, b) ()
x.field x[index] f(x, named=x) x.method(args)
x + y  x - y  x * y  x / y  x % y
-x  not x
x == y  x != y  x < y  x <= y  x > y  x >= y
x and y  x or y       # short-circuit
x in xs
a if condition else b
```

`+` numérico, string, bytes, lista. `-`,`*`,`/`; `%` inteiro. `/`,`%` checam divisão por zero. `%` em float rejeitado. `==`,`!=`. Ordenação numérica/string/bytes. `in` lista/string. Condicional + ifs.

```python
if condition:
    ...
elif condition:
    ...
else:
    ...

while condition:
    ...

for item in list:
    ...

with fs: Fs, stdio: Stdio:
    ...

return
return value
raise ExceptionName(...)

match value:
    case _:
        ...
    case name:
        ...
    case 443:
        ...
    case true:
        ...
    case "x":
        ...
    case Constructor:
        ...
    case Constructor(x, y) if x > 0:
        ...
    case Constructor(value=x, label=y):
        ...
    case Constructor(value=x, label=y) if x > 0:
        ...
    case 1 | 2 | 3:
        ...
    case None | Some(_):
        ...
    case [a, b]:
        ...
    case [a, ...rest]:
        ...
    case []:
        ...
    case (a, (b, c)):
        ...
    case Some(x):
        ...
    case None:
        ...
    case Ok(value):
        ...
    case Err(error):
        ...
```

Assignment `x = value`, `x.field = value`, `x.nested.field = value`, `xs[index] = value`. Variável registro/lista exige `let mut`. Campo registro verificado; list element type verificado; index `int`, bounds runtime; evaluation order target-index → value onde aplicável; value before write; no index-nested, arbitrary target, string/bytes mutation. Shadowing. Blocos. Match arms são blocos; arm value = última expressão ou `unit`, salvo `return`/`raise`. Match expression. Guards. Constructor matching payload posicional ou named; `case Named(value=x, label=y):` reordena campos named para ordem declarada. Named matching funciona para enum + record + exception; todos payloads precisam estar nomeados na declaração. `case Named(value=x, label=y):`, named + positional mixed em constructor patterns não; campo duplicado/desconhecido/ausente + tipo conflitante rejeitado. 

Or-patterns recursivos `P1 | P2`. Shared bindings em match-arm OR: ambos alternatives ligam exatamente os mesmos nomes, tipos unificados, guard compartilhado avaliado no máximo uma vez após primeiro alternative matching; body compartilhado; short-circuit; matching order preserved. `_` dentro payload; OR aninhado; no-var OR; exaustividade considera todas raízes OR. OR com shared vars **dentro** constructor/list/tuple/named payloads suportado; patterns são expandidos recursivamente em disjunctive normal form. Ambos alternatives nested OR ligam exatamente os mesmos nomes + tipos; order + shared guard + body preservados; shared vars em root + nested `case`. 

List rest patterns `[a, b, ...rest]`. `[a, ...rest]`, `[a, b, ...rest]`, `[...rest]`. `...rest` só como último elemento; no mixed `[a, ...rest, b]`, no tuple rest; `rest` liga `list[T]`; prefix patterns inclusive shared OR; `[...rest]` matching qualquer lista + exaustivo; `[a, ...rest]` requer len>=1; `[a,b,...rest]` len>=2; `[a,b]` exact len=2; `[]` empty; extra elements matched by rest; scrutinee evaluation once + matching order. 

Exaustividade para bool/unit/enums/records/options/results; listas recursivas `[]`, `[x]`, `[x, ...rest]`, `[x,y,...rest]`, exact lengths + nested OR/payloads quando provados; padrões complexos fora destes casos requerem `_` ou var quando não provados; constructor patterns recursivos. Constructor patterns `Some`, `None`, `Ok`, `Err`. 

### Try exceptions

```pia
try:
    risky()
    1
case PermissionError(message, code) if code > 0:
    print(message)
    0
case Other:
    raise Other
case _:
    2
```

`case` alinha com `try`; body cases indentados. `exception PermissionError(str, int)`. Pia `raise`. Handlers ordered; patterns + guards + nested + shared OR checked against exception; handler result type unified; body trailing expression only constrains result if produces value; try expression. First matching case + guard; unmatched handler rethrows original; nested try uses innermost frame; handler runs after frame restored; uncaught `raise` aborts; `panic`, assertion, runtime checks, allocation failure remain fatal. Outer mutable generated locals preserve state at exception.

Optional `finally:` after zero or more `case` handlers, with `try ... case ... finally ...` indentation. `TryFinally` finalizer runs after `try` + selected case on normal completion, after unmatched rethrow + case rethrow + Pia `raise`, on nested `try`, on `return` in body/case, and before outer `finally`. Return value evaluated before finalizer. Finalizer block checked against original scope + output discarded; no expression inside `finally` changes `try` output. `return` inside `finally` returns from current function; `raise` inside `finally` replaces pending `raise`/`return`; `return` inside `finally` runs remaining outer `finally`. On exceptional path, Pia `raise` inside `finally` replaces original `raise`; original is not rethrown. `finally` does **not** catch `panic`, assertion, runtime checks, integer overflow, bounds, allocation, tag/match checks, uncaught `raise`, C failure; no implicit resource reclamation, resumable exceptions, async cleanup. `fail` remains conservatively inferred. Não há unsafe.

**`errdefer`:** `errdefer:` + indented cleanup block inside current block. Cleanup runs only if remaining current block exits exceptionally through Pia `raise`, rethrow, `raise` replacement incl `finally`, with nested `errdefer` innermost-first + outer order; original rethrows. It does not run on normal completion or `return`, and does not convert runtime checks, `panic`, assertion, allocation, C failure, uncaught `raise` outside generated Pia rethrow, async failure. It does not replace `finally` when cleanup must run on normal + error + `return`; it does not reclaim memory + has no `errdefer mut`. If cleanup itself `raise`, pending original `raise` is replaced; if cleanup `return`, current function returns instead of appended rethrow, matching `try/finally` return replacement. Cleanup checked against current scope + output discarded. No implicit resource reclamation.

### Tipos

```text
unit bool int float str bytes
list[T] option[T] result[T,E]
tuple: (T, U, ...)
named records/enums; `record Name[T]`, `enum Name[T]`; per-call inference + construction + matching + fields
Module.Named
T -> U                    funções top-level + closures `fn`; chamada indireta; shared cells

def id[T](value: T) -> T     funções genéricas checked; type params; nested T; recursion
def choose[T, U](left: T, right: U) -> T
type Alias = Target          aliases transparentes; expansão recursiva rejeitada; aliases expostos/importados
type Alias[T] = Target      aliases transparentes genéricos; type args + nested + arity; expansão recursiva rejeitada
opaque Name                 tipo nominal abstrato; construção só no módulo; contrato kind=opaque
opaque Name[T]              tipo nominal abstrato genérico; type params verificados + contrato; sem fields/payload adicional
```

Funções first-class referenciam funções top-level checked + closures. **Closures `fn`:** sintaxe `fn(param: T) -> Ret: block`, `fn(param:T): expr`, params checked + shadowing, return checked/inferred, type `T->U`, nested `fn`, capture lexical in-scope cells por referência compartilhada (`let` + `let mut`), inner + outer mutation, shadowing, returned closures escaping scope, independent environments, aliases shared, nested `match`/`for`/`try` scope, conditional + higher-order calls, evaluation order; generated C env pointer + `PValue*` shared cells; closure equality checks fn + env identity; inside user-defined generic functions + type params. **Conservative cap/effect/trust scan** recursa closure body; caller checking conservador, não só at called-time. 

**Recursão local:** `let rec name = fn(...): ...` permite recursive checked `fn` value; captures `name` shared cell; no `let rec mut`; `let rec` requires `fn`.

**Named args on `fn` calls:** checked `fn` param names retained in `TFunNamed`. `f(a=x, b=y)`, named + mixed named + positional, reorder named fields when order permits; evaluation order preserves supplied left-to-right + reorders output only for called params. Duplicate + unknown + missing + conflict rejected; `let rec`, shadowing + generated-C tested. Supported only for checked `fn`, not builtins + constructors; top-level `def` uses separate `check_arguments`.

**Partial application:** `f(a, b, ...)` returns checked closure for remaining params; chained calls; independent partials; supplied args evaluate once left-to-right; type conflicts + too many args rejected. Checked `fn`; plain-positional `fn` + `closure` + top-level no-named + no-default cases; named + mixed + reordered + partial + full + optional verified for checked `fn`.

**Optional `fn` params:** `name: T = default`. Required params can't follow defaults; checked defaults typecheck + unify; per-call inserted checked value. Named + mixed + reordered + partial + full calls; omitted params use defaults in declaration order when required params no longer block; supplied args evaluate once left-to-right; default expression eval only when omitted. Conflict + unknown + missing + duplicate + arity + type rejected; shadowing + `let rec`; generated-C + contract `=?`. Contract doesn't render default expression value.

**First-class constructors + builtins:** `let f = Box`, `let f = One`, `let f = Empty`, `let f = Payload`, `let f = ConstructorName` for checked constructors when constructor token stands alone in `let name = ConstructorName`. Registered record + enum + exception constructors; generic + `Some` `Ok` `Err`; applied construction unchanged. Built-in `print`, `secure_log`, `len`, `clone`, `to_str`, `to_int`, `to_float`, `panic`, `assert`, `declassify`. String functions (`trim`, `lower`, `upper`, `starts_with`, `ends_with`, `replace`, `split`, `join`) are ordinary first-class functions when imported from `std_string`. First-class `len` list-only; first-class `to_int` + `to_float` `str`-only; first-class `assert` one-arg; first-class `panic` `str`; no optional first-class `assert`.

**Não inclui:** named args on `fn` + constructors beyond checked `fn`, `None` first-class, constructor disambiguation, constructor capture restrictions, anonymous self-recursion `fn name`, async closures, closure type params `fn[T]`, `fn(mut ...)`. Assignment to captured `let` rejected; assignment to captured `let mut` allowed. No C-exposed raw pointers.


**User-defined generic functions:** `def id[T](value: T) -> T`, `def wrap[T](value:T)->option[T]`. Type params per-function; syntax `def name[T, U](...)`; usage in `list[T]`, `option[T]`, `result[T,U]`, tuples, `T -> U`, return + params; per-call fresh type variables; independent calls; recursion; inference; explicit type annotations; generated-C type erasure; `.piai` `type_params`, rendered `T`; exposure. **Unconstrained scheme** for type params without `:`; unconstrained `T` cannot use operations requiring a checked constraint; per-call type conflicts rejected; duplicate params rejected.

**Minimal checked type constraints:** `def min[T: Ordered](a: T, b: T) -> T`, `def same[T: Eq](a: T, b: T) -> bool`, `def add[T: Num](a: T, b: T) -> T`, `def render[T: Show](value: T) -> str`, `def duplicate[T: Clone](value: T) -> T`. Syntax `T: Ordered`, `T: Eq`, `T: Num`, `T: Show`, `T: Clone`. Known `Ordered`, `Eq`, `Num`, `Show`, `Clone`. `T` satisfying `Ordered` can order `int`, `float`, `str`, `bytes`; checked `a < b`, `a <= b`, `a > b`, `a >= b`; per-call inference + concrete conflicts + `Ordered` conflict + type conflicts + missing + arity + unknown + duplicate; per-call type args checked after inference. Caller `def caller[T: Ordered](...)`, per-call `Ordered`. `Ordered` type args can't be `unit`, `list`, `option`, `result`, tuples, records, enums, functions, `exn`. `Num` checked type args `int`, `float`; per-call `int` + `float` independently but no promotion + no mixed `int` `float` same-T conflict; checked `+`, `-`, `*`, `/`, unary `-`; no `%`, ordering + `Eq` + `Ordered` implication. `Eq` checked type args incl `unit`, `bool`, numeric, `str`, `bytes`, lists, tuples, `option`, `result`, records, enums; `Eq` rejects function values + `exn`; `Ordered` doesn't imply `Eq`. `Show` required for `to_str` on type parameter; `Show` checked concrete type args except function values + `exn`; tested incl `unit`, `bool`, numeric, `str`, `bytes`, lists, tuples, `option`, `result`, records, enums; `Show` rejects function values + `exn`; `Ordered`, `Eq`, `Num` don't imply `Show`. `Clone` checked concrete type args except function values + `exn`; tested incl `unit`, `bool`, numeric, `str`, `bytes`, lists, tuples, `option`, `result`, records, enums; `clone(value)` returns independently recursively cloned value; `Clone` rejects function values + `exn`; `Ordered`, `Eq`, `Num`, `Show` don't imply `Clone`; built-in `Clone` cloning can't be customized. **`where` clauses:** `def min[T](a: T, b: T) -> T where T: Ordered`, `def render_if_same[T](left: T, right: T) -> str where T: Eq, T: Show`. `where` attaches checked `Ordered`, `Eq`, `Num`, `Show`, `Clone` + user-defined trait constraints before `:`. Comma-separated `where T: Kind, U: Kind`; repeated clauses for same `T`, e.g. `where T: Eq, T: Show`; inline `[T: Kind]` + `where T: Eq` can combine; duplicate constraints + duplicate type params rejected; no `+` chaining. `where` is checked at registration + propagation + per-call inference + caller + concrete type args + conflicts + arity + unknown + duplicate. Constraint name unknown + type param unknown rejected. `Clone` on type parameter requires `Clone`; concrete `clone` type args checked; `Clone` conflict + type conflict + arity + unknown + duplicate rejected; per-call inference + caller propagation + generated-C + contract verified. Constraints only on user-defined generic `def`, not record + enum + opaque + transparent alias + exception; full typeclass features; constraint alternatives; variance; higher-kinded; specialization. `.piai` emits `type_param_constraints` + `type_params`.

**Checked user-defined traits:** syntax `trait Render`, `trait Container[T]`, `impl Render for int`, `impl Container[int] for list[int]`, `Self`, `T`. Trait type params checked + duplicate rejected; `Self` reserved receiver type; type argument checking + type arity + conflicts + unknown + invalid + duplicate. Example `impl Container[int] for list[int]`. Trait method declarations `def render(value: Self) -> str`, `def first(value: Self) -> T`; first param `Self`; `Self` + trait type param substitution; return + parameter matching; multiple methods. `impl Container[int]` checked against `Container[int]`; implementations for `Container[int]`, `Container[str]`, matching concrete targets. `where X: Container[int]`, `where X: Container[T]`, `where X: Container[U]`, `where T: Render`. Constraint type args checked; type args can be checked concrete or referenced type params in checked registration; concrete generated-C + contract + inference verified for `Container[int]`, `Container[str]`, `Render`. Caller + callee propagation; per-call inference; generated-C dispatch keyed by checked type args; `.piai` `type_param_constraints` renders `Render`, `Render[int]`, `Render[T]`; trait kind + type params + methods + implementations; contract reproducibility. Concrete implementations checked + unknown trait + method + type + constraint + caller + concrete + type + return + arity + mismatch + conflict + duplicate + type params + implementations + methods; duplicate type args + duplicate trait args + type args on `Render` + `Render[int]` checked. Method receiver `value.render()`. Example:

```pia
trait Render:
    def render(value: Self) -> str

impl Render for int:
    def render(value: int) -> str:
        return to_str(value)

def render_it[T](value: T) -> str where T: Render:
    return render(value)
```

```pia
trait Container[T]:
    def first(value: Self) -> T

impl Container[int] for list[int]:
    def first(value: list[int]) -> int:
        return 1

def first_int[X](value: X) -> int where X: Container[int]:
    return first(value)
```

**Shared `PiaDict` generated dictionary records:** generated `PiaDict`, `P_DICTIONARY`, `rendered_type_args`, `concrete_dispatch_targets`, `associated_type_mappings`, `nested`, matching keys + concrete dispatch target + rendered type args + associated type mappings + nested dictionaries. Shared `PiaDict` `PValue` dictionary keys per type param + trait + checked kind replace per-method + per-kind string keys; per-method concrete dispatch targets + rendered type args + associated type mappings + nested `Self::Item` dictionaries are stored in shared records. Concrete matching impls emit rendered type args + associated type mappings + nested. Caller + callee + forwarder + generated + checker-generated + user-defined closure + concrete + type-param + alias + shadowing + `X: Container[T]`, `X: Container[U]`, `X: Container[int]`, `X: Container[str]`, `X::Item`, `Self::Item`, `X::Nope`, `Ordered`, `Eq`, `Num`, `Show`, `Clone`, `Render`, `Render[int]`, `Render[T]`, `Container`, `Container[int]`, `Container[str]`, `Container[T]`, `Container[U]`, `rendered_constraint`, `rendered_type_args`, `rendered`, `render_it`, `render_with_label`, `render_if_same`, `rendered`. **Sharing boundary:** hidden params are one shared `PiaDict` per type param + trait + checked kind, not per-method + per-kind keys; full typeclass dictionary sharing + coherence + full inference remain reserved.

**Checked-kind runtime dictionary dispatch:** `Ordered`, `Eq`, `Num`, `Show`, `Clone`. Hidden per-type-param + per-kind `PiaDict` keys carry concrete `trait_type_key`s per call; keys forward inside constrained generic callers + generated callers + forwarders + generated + checker-generated + user-defined closures; first-class aliases + alias chains + shadowing + independent per-call inference verified. `Ordered` `less`, `less_equal`, `greater`, `greater_equal`; `Eq` `equal`, `not_equal`; `Num` `add`, `subtract`, `multiply`, `divide`, `negate`; `Show` `to_str`; `Clone` `clone`. Generated checked-kind type-param dispatch + generated concrete checked-kind dispatch entries keyed concrete type key + rendered type args + matching keys + `rendered_type_args`; generated dispatch uses `Check.trait_dispatch_name`, `Check.rendered_type_args`, `strcmp`, safe `PValue`, `pia_fail`. Concrete generated checked-kind dispatch calls checked `pia_compare`, `pia_equal`, `pia_add`, `pia_arith`, `pia_neg`, `pia_to_str`, `pia_clone`; concrete type-param type args + concrete receiver type args + type key matching verified. Concrete checked-kind ops on concrete receivers remain checked; concrete calls into checked-kind generic fns forward matching concrete key. Checked type args + rendered type args + rendered constraints + `rendered_constraint` + `Check.trait_dispatch_name` + `Check.rendered_type_args` preserved. Concrete `unit`, `bool`, `int`, `float`, `str`, `bytes`, lists, tuples, `option`, `result`, records, enums; concrete `int`, `float`, `str`, `bytes`, `list[int]`, `list[str]`, `(int,int)`; `Render`, `Render[int]`, `Render[T]`, `Container`, `Container[int]`, `Container[str]`; `X::Item`, `Self::Item`, `X: Container[T]`, `X: Container[U]`, `X: Container[int]`, `X: Container[str]`; generated-C + contract + reproducibility verified. No checked-kind customization + no per-type monomorphization of checked Pia source claimed; per-type concrete dispatch entries are generated.

**Partial checked associated types:** `trait Container[T]: type Item ...`; `Self::Item`; `X::Item`; concrete impl `type Item = int`. Trait associated names cannot conflict with trait type params + `Self`; impl associated names cannot duplicate + cannot add + cannot omit required entries; impl types match `Self::Item` projections after `Self`, `T`, + associated-type replacement. `X::Item` requires type parameter `X` to carry a matching `X: Container[int]`, `X: Container[T]`, + checked type-arg variants; `X::Item` + `Self::Item` are checked in params + returns + nested checked types; unknown + duplicate + missing + mismatch + arity + type conflicts rejected. Per-call inference remains call-local for concrete impls; independent `int` + `str` `Container` impls can use the same method + `Self::Item` without sharing inference. `X::Item`, `Self::Item`, trait type args + `type_param_constraints` render in `.piai`; generated-C rewriting covers checked impl params + returns + generated dispatch; generated-C dispatch verified for concrete impls + type-param type args. Hidden per-method runtime dictionary keys select concrete impls inside `X: Container[T]`, `X: Container[U]`, `X: Container[int]`, `X: Container[str]`, + `X::Item`; keys propagate through generated callers + forwarders + generated + checker-generated + user-defined closures; first-class aliases `let f = typed_arg; f(...)`, alias chains `let g = f`, shadowing + per-call inference verified; dictionaries are supplied per call, not captured at alias binding. `X: Container[T]`, `X: Container[U]`, + concrete type-arg inference + conflicts checked. Concrete `X: Container[int]`, `X: Container[str]`, `X: Container[T]`, `X: Container[U]`, `X::Item`, `Self::Item`, + independent per-call checks verified; contract + generated-C + reproducibility verified. Example:

```pia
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

def first_item[X](value: X) -> X::Item where X: Container[int]:
    return first(value)
```

**Remaining checked trait restrictions:** no associated-type GATs; no associated type defaults; no associated-type constraints; no trait-level associated type aliases; no fully-qualified `<X as Container>::Item`; no projections on concrete receiver types; no `Self::Item` outside checked trait scope; no associated type projections on unconstrained + wrong-trait + unknown-name type params; no generic methods; no defaults; no supertraits + implications; no `Self` type args; no customization of checked `Ordered`, `Eq`, `Num`, `Show`, `Clone`; no `+` chaining; no constraint alternatives; no specialization; no orphan + coherence + overlap checks beyond duplicate local implementations; no typeclass declarations for records + enums; no `where` on checked `fn`; no external trait registration API; no implementations on type params + unsupported targets incl `option`, `result`, function, `exn`, type-param `list[T]`; concrete target implementations incl `list`, tuple + named + unparameterized concrete + `list[int]`, `list[str]`, `(int,int)`; no implementations on `option[int]`, result targets; no implicit conversions; no named trait method args; no full trait type-arg inference; no checked-kind customization beyond checked-kind dispatch; no per-type monomorphization of checked Pia source; per-type concrete dispatch entries generated; no checked-kind dictionary sharing beyond key forwarding + generated concrete dispatch; no full typeclass runtime dictionary sharing; no runtime dictionaries on unsupported targets; no full typeclass `where`. **Checked `where` + trait constraints apply only to user-defined generic `def`.**

**User-defined generic records + enums:** `record Box[T]: value: T`, `enum Choice[T]: Empty One(T) Named(value: T, label: str)`. `record Name[T, U]`, `enum Name[T, U]`; type params in fields + payloads incl nested `list[T]`, `option[T]`, `result[T,E]`, tuples, `T -> U`, `Name[T]`, recursive `Name[T]`; per-construction + per-match + per-field fresh inference; independent type args; conflicts + unknown + duplicate + missing + type-arity rejected; positional + named construction + matching; shared OR; recursive exhaustiveness; field + nested field + field assignment; type-param names duplicate rejected; construction + matching inside user-defined generic functions; generated-C type erasure; `.piai` `type_params`, rendered `T`, constructor fields; exposure. Concrete fields + concrete defaults supported; defaults on fields whose type mentions type params rejected. **Generic exceptions:** `exception Box[T](value: T, label: str)`, `exception One[T](T)`. Type params in payloads incl nested types; per-construction + per-match independent type vars; payload + named matching + shared OR + conflicts + duplicate + missing + unknown rejected; output `exn`, generated-C type erasure. Construction + matching inside generic functions. Named construction requires all payloads named. **Não** inclui generic constructor `Box[T](...)` syntax; full typeclass features; variance; higher-kinded types; generic constructors `Constructor[T](...)` separate syntax; specialization; generic async; type-level computation; named type args `id[int](...)`. Fora do perfil: async, spawn runtime, linearity, ownership/borrow checking.

## Biblioteca Pia em `stdlib`

Preferir libraries Pia puras sobre novos builtins core; fronteira core/biblioteca em `docs/CORE.md`, pacotes futuros em `docs/PACKAGES.md` (especificação, não implementado). `std_list`, `std_string`, `std_path`, `std_math`, `std_option`, `std_result`, exposed APIs, type restrictions e resolução documentados em `stdlib/README.md`. Módulos locais prevalecem; `PIA_STDLIB`; installed shared Pia libraries; `dune install`. No compiler core change required for feature-level additions.

## Biblioteca padrão

Builtins core (primitivas): `print`, `secure_log`, `len`, `clone`, `to_str`, `to_int`, `to_float`, `panic`, `assert`, `declassify`. `print`/`secure_log`, `panic`/`assert`, `declassify` restrições acima; somente `print`, `secure_log`, `panic`, `assert` recebem verificação transitiva automática listada. Algoritmos `starts_with`, `ends_with`, `trim`, `lower`, `upper`, `replace`, `split`, `join` são funções da biblioteca `std_string` (fonte Pia pura, import explícito, verificadas como funções comuns, sem caps/efeitos); semântica preservada da implementação anterior em C: `replace`/`split` rejeitam separador vazio via `panic`, replace left-to-right não sobreposto, `split` preserva segmentos vazios inclusive o final, case conversion + trim ASCII (espaço, `\t`, `\n`, `\r`, `\x0b`, `\x0c`), sem locale/Unicode normalization. Strings preservam comprimento + NUL.

## Semântica

- left-to-right em expressões/argumentos; `and`/`or` short-circuit; `if`/`elif` só avalia branch escolhido; `elif` só avalia condição se anterior false; `match` em ordem; guard só após pattern; defaults verificados; argumentos nomeados/posicionais reordenados; recursão.
- avaliação left-to-right + construction; output evaluation order testado.
- `raise`, `panic`, `assert`; `try/case` captura `raise`, não runtime checks; runtime checks para bounds, divisão por zero, integer overflow, tags, match, alocação; uncaught `raise`, `panic`, assertion + runtime checks abortam; `fail` em efeitos não implica captura.

### Módulos

`Exposed(m)` = `#[expose]`, ou itens com `expose(all)`/`expose(*)`, + confirmação,, ou vazio. inside sees internal + exposed; outside exposed. `_name` não concede nem remove exposição. `#[expose]` names verificados; duplicatas. Construtores/campos conforme checker. Funções/tipos/valores/exceções. Tipo privado em assinatura pública (`E_TYPE_SIGNATURE_PRIVATE`); construtor não exposto (`E_CONSTRUCTOR_UNEXPOSED`); `E_IMPORT_UNEXPOSED`, `E_IMPORT_UNKNOWN_MODULE`, `E_IMPORT_UNKNOWN_NAME`, `E_EXPOSE_UNKNOWN`, `E_EXPOSE_DUPLICATE`. Contrato `.piai` emite fields/constructors verificados do tipo exposto. `print(secret-derived)` só rejeita flows comprovados.

`unseal=m|*`, `legacy-visibility`; `release` rejeita `unseal`, `legacy`, `dev_only`, expose all/* quando aplicável. `no_expose_all`, `no_expose_all_in_release`. `eval`/`exec` proibidos. `no_dynamic_eval`. `unseal` não edita fonte, não cria trust, não persiste contrato release. 

### Capacidades

Caps: `fs`, `net`, `rng`, `db`, `env`, `stdio`, `time`, `plugin`, `crypto`, `process`, `unsafe`, `root_capability`. With types: `Fs`, `Net`, `Rng`, `Db`, `Env`, `Stdio`, `Time`, `Plugin`, `Crypto`, `Process`, `Unsafe`, `RootCapability`.

```text
CapReq(f) ⊆ CapMod(m), se módulo tem envelope
CapFun(f) ⊆ CapMod(m), se função tem #[cap] e módulo tem envelope
CapReq(f) ⊆ CapCaller(caller) ∪ with, se checking ativo
```

Checking ativo quando módulo/função/caller `#[cap]` ou `no_ambient_capabilities`. Função sem `#[cap]` herda permissão; contrato emite `CapReq`, não `CapMod`. `with` adiciona caller caps; não injeta runtime capability porque nenhuma operação privilegiada interna precisa. Não há `RootCapability` derivation, linearity, attenuation checks, runtime grants nem ambient authority enforcement em todo perfil.

### Efeitos

```text
EffectReal(f) ⊆ EffectMod(m), se módulo
EffectReal(f) ⊆ EffectCaller(caller), se caller
EffectFun(f), if explicit, restricts
pure = ∅
```

Checking ativo quando módulo/função `#[effect]`. `print`/`secure_log`: `stdio`; `panic`/`assert`: `fail`. Transitive inference. Não há runtime effect handler; async/spawn não executam.

### Trust

Verificado: clauses; `signed`, `hash`, `require signed`, `require signed by key`, `reject if unsigned`, `root`, `allow`; module→exposed; caller `require`; `require_trusted_imports`; trust não pode ser inventado; `hash` sha256 do fonte no contrato. **Não** verifica assinatura criptográfica, chave confiável, revogação, rotação, allowlist real, origem remota, package hash externo nem `require hash`. 

### IFC mínimo

`secret`, `public`, `trusted`, `untrusted`, `tenant`. `#[data(secret)]` value + return. `print(secret-derived)` rejeitado quando comprovado; f-strings; `declassify(value, reason="...", authority="...")`; `secure_log`. Secret/public. `trusted`/`untrusted`/`tenant` atributos verificados, fluxo completo não. Sem `Secret[T]`, `Untrusted[T]`, `TenantScoped`, `SafeHtml`, `TrustedSqlString`, `UrlTrusted`, `ShellCommand`, `FilePathSafe`, `Key`, `AuthorizationProof`, `no_public_secret`, `no_tenant_leak`, `explicit_declassify` enforcement além do listado.

## Contrato `.piai`

JSON schema `0.1`, output ordenado. Módulo: name/version/origin/package/hash/provenance_signature/trust_root/allowlist/policy, caps/effects/trust, exposed_items, dependencies, confirm. Função: type_signature, params, `has_default`, required/caller caps, module cap ceiling, effects, trust, data, origin/hash. Record fields/constructor. Enum constructor + named payload. Somente expostos; sem `_nome`, corpo interno ou private constructors não listados. Tipos auxiliares verificados. `has_default` não renderiza expressão default; valor verificado permanece no fonte. Caps/effects emitidos são *inferidos reais* quando não explicitamente restringidos. Dependências externas verificadas (hash/signature) não.

## Backend C99

C99 runtime tagged `PValue`; unit/bool/int/float/str/bytes/list/tuple/record/enum/exception. Construtores. C99 safe. Checked `malloc/realloc`; no exposed raw pointers; no `null`; checked integer arithmetic + overflow; numeric conversions checked; bounds; length-preserved strings incl NUL; no string truncation; safe construction; runtime tag checks; constructor verified compile-time. Module-level value ordering. `main`, `main(argv: list[str])`, process args. 

**Memory:** no GC; allocations remain valid until process exit; no `free`; no checked use-after-free; possible long-process leaks. `malloc` checked. Caught `raise` uses C `setjmp`/`longjmp` + explicit `pia_exn_top` restoration; `finally` runs generated finalizer blocks but does not reclaim allocations; uncaught `raise` aborts. No implicit resource cleanup; `errdefer` + `finally` do not reclaim allocations. No runtime-check unwinding, `panic` unwinding, or C++ stack unwinding. No concurrency. No formal proof, sanitizer certification, valgrind/fuzzing; tests build C + run.

## Diagnósticos

`Diagnostic` severity/code/span/message/notes/hints. Stable `E_LEX_*`, `E_PARSE_*`, `E_EXPOSE_*`, `E_IMPORT_*`, `E_TYPE_*`, `E_MATCH_*`, `E_MUTABILITY`, `E_CAP_*`, `E_EFFECT_*`, `E_PURE_VIOLATION`, `E_TRUST_*`, `E_SECRET_PUBLIC`, `E_DECLASSIFY`, `E_BUILD`, `E_IO`, `E_USAGE`, `E_RUN`, `E_TEST`. Lexer/parser expression spans; typechecker item spans; expected/got; exposure; caps/effects; trust; notes/hints. Rendered source snippets com linha + caret quando span aponta arquivo legível; no color rendering, multi-error recovery, automatic rename.

### `pia check --json`

Success output `[]`; failure output array `Diagnostic.render_json`. Fields `severity`, `code`, `span`, `message`, `notes`, `hints`. `span=null` or `{file,start_pos,end_pos}`; positions `{offset,line,column}`. `severity=error|warning`. JSON escaping incl quotes/backslash/control; ordered output + stable field order; checker `E_TYPE_*`, lexer + parser, `E_IO`, `E_USAGE`. `E_TEST` from `pia test`. No output mixed with plain rendering. No multi-error recovery. 

### `pia fmt`

`pia fmt <file.pia>` prints formatted source; `pia fmt --write <file.pia>` (`-w`) rewrites in place; `pia fmt --check <file.pia>` exits nonzero + `E_FORMAT` when formatting differs. Safe whitespace formatter: strips trailing spaces, trims leading + trailing blank lines, collapses consecutive blank lines, converts leading tabs to spaces, ensures one final newline, normalizes CRLF. It does **not** re-indent or rewrite Pia syntax; it is not a full pretty printer. 

### `pia doc`

`pia doc <file.pia>` checks source + prints Markdown containing a title + deterministic checked `.piai` contract JSON fenced block. Exposure + checking rules match `pia contract`. It emits verified contract information, not reserved free-form documentation comments or full HTML/LSP rendering. 

### `pia new`

`pia new <directory>` creates a new directory + `main.pia` with checked `main` printing `hello, pia`. Existing destinations are rejected; no packaging registry + no generated scaffolds beyond `main.pia`. 

### `pia clean`

`pia clean [directory]`, directory default `.`, recursively removes generated `.exe`, `.exe.c`, `.build.log`, `.test.log`, `.piai`, `.test`, preserves `.pia` source + unrelated files; skips `_build` + dot directories. 

### `pia explain`

`pia explain <diagnostic-code>` prints concise registered explanation. Case-insensitive code. Unknown codes `E_USAGE`. `pia check --json` remains authoritative for emitted diagnostics; no autofix + no full diagnostic recovery. 

### `pia repl`

`pia repl`. Simple checked expression REPL; each non-empty line except `quit` + `exit` is evaluated by generated `print(expression)`. Prompts `pia> `. No persistent let bindings, declarations, imports, multi-line expressions, or async; generated temp artifacts cleaned. 

### `pia watch`

`pia watch [file.pia] [check|build|run|test] [--once]`. File default `main.pia`, action default `check`. `--once` runs action once. Otherwise poll mtime every 0.5s + run on initial + changes. `check`, `build`, `run`, `test` share checked compilation; `test` uses `pia test` on explicit `.pia`; no directory recursive watch, no LSP + no incremental compiler cache. 

## Comentário policy

Comments explain **why**, never **what**. Code readable. No obvious comments. Pia `#`. Generated C no comments. We add comments only for invariants, external restrictions, project choices. 
