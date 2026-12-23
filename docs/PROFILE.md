# Pia — perfil verificado implementado

Este documento descreve o que o compilador **realmente verifica e executa**. Os documentos `LANGUAGE`, `FEATURES`, `CHECKING`, `SECURITY`, `MODULES`, `CONTRACT`, `COMPILER`, `GRAMMAR`, `EXAMPLES`, `ERRORS` e `MODULES` permanecem referências mais amplas. Quando houver diferença, este perfil e os testes em `tests/test_*.ml` descrevem o comportamento implementado.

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

- comentários `--` até fim de linha e `*- ... *-` multilinha (sem fechar: `E_LEX_UNTERMINATED_COMMENT`); atributos `#[...]` inalterados;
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
#[effect(pure|io|fs|net|crypto|process|rng|env|stdio|time|fail|async|spawn|unsafe)]
#[privileges(filesystem.read, filesystem.write(max_bytes=N), net.*, ...)]   (ver §Privilégios)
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
#[privileges(...)]
#[trust(...)]
#[data(secret|public|trusted|untrusted|tenant)]
#[derive(eq|show)]     verificado + codegen: derive(show) emite pia_show_<tipo> por tipo (records/enums, aninhamento por dispatch) usado pelas entradas concretas de Show; derive(show) em tipo #[data(secret)] ou com campo de tipo secret é rejeitado (E_DERIVE_SECRET), em opaque também (E_DERIVE); derive(eq) rejeita campos função/exn (E_DERIVE) e usa o dispatch Eq estrutural existente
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
1 1_000 0xFF 0b1010 1.5 1e3 1.0e-3 true false unit
"str" b"bytes" f"x={x}"
[a, b] (a, b) ()
[expr for item in xs]  [expr for item in xs if cond]   # comprehensions: single variable, optional filter; desugared to an immediately-invoked closure accumulating into a synthetic list (collection parsed at or-level: parenthesize conditional collections)
x.field x[index] f(x, named=x) x.method(args)
x + y  x - y  x * y  x / y  x % y
x & y  x | y  x ^ y  x << y  x >> y
-x  not x  ~x
x?            # propagate option/result (postfix)
x == y  x != y  x < y  x <= y  x > y  x >= y
x and y  x or y       # short-circuit
x in xs
a if condition else b
```

`+` numérico, string, bytes, lista. `-`,`*`,`/`; `%` inteiro. `/`,`%` checam divisão por zero. `%` em float rejeitado. `==`,`!=`. Ordenação numérica/string/bytes. `in` lista/string. Condicional + ifs. Bitwise `&`/`|`/`^`, shift `<<`/`>>` e `~` são inteiros apenas (checados; contagem de shift fora de 0..63 falha em runtime); precedência: multiplicativo > aditivo > shift > `&` > `^` > `|` > comparação. `x?` (postfixo) propaga `option`/`result`: reescrito pelo checker para `match` com `return None`/`return Err(e)` no braço de falha, exigindo que o retorno da função envolvendo seja o `option`/`result` correspondente (erro de tipo caso contrário). Atribuição composta `+=`/`-=`/`*=`/`/=`/`%=`/`&=`/`|=`/`^=`/`<<=`/`>>=` dessugara para `alvo = alvo <op> valor` sobre os mesmos alvos da atribuição simples (variável, campo, índice; índice é avaliado duas vezes, como na forma expandida). Blocos terminados em `return` são divergentes no checker (tipo fresco que unifica com braços irmãos de `match`/`if`/`try`). `break`/`continue` são statements de loop com rejeição fora de loops, em closures, corpos `select`, `spawn_scope` (`E_LOOP`) e corpos/finalizadores `try/finally` (onde pulariam finalizadores ou a saída do escopo); o desugar de `for` incrementa o índice sintetizado antes do corpo para `continue` avançar. Promoção int→float: pares int/float concretos promovem em `+ - * /`, comparações e igualdade (resultado float/bool conforme a operação); `%` e bitwise/shift seguem inteiros apenas. Tail calls de recursão direta fora de `spawn_scope` em funções sem dicionários de trait são garantidas: argumentos avaliados em temporários, finalizadores executados, parâmetros reatribuídos e `goto` para o início do corpo (constante em stack; recursão mútua e closures não otimizadas).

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

Exaustividade completa via algoritmo de utilidade de matrizes de padrões (Maranget specialize/default) sobre os roots sem guard: cobre união de casos (ex.: `true`+`false` cobrem `_`; `Some(true)`+`Some(false)` cobrem `Some(_)`), escalares sem wildcard são não-exaustivos (`int`/`str`/`float`/`bytes` só com literais → `E_MATCH_NON_EXHAUSTIVE`), tuplas por combinações, listas via forma cons (`[]`/`Cons`, rest patterns), enums/records/options/results por construtores com substituição de type args, or-patterns aninhados expandidos na matriz. Tipos abertos/desconhecidos (ex.: `exn`, parâmetros de tipo, funções) usam a matriz default: só wildcard/variável fecha a cobertura. Constructor patterns `Some`, `None`, `Ok`, `Err`. 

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

Optional `finally:` after zero or more `case` handlers, with `try ... case ... finally ...` indentation. `TryFinally` finalizer runs after `try` + selected case on normal completion, after unmatched rethrow + case rethrow + Pia `raise`, on nested `try`, on `return` in body/case, and before outer `finally`. Return value evaluated before finalizer. Finalizer block checked against original scope + output discarded; no expression inside `finally` changes `try` output. `return` inside `finally` returns from current function; `raise` inside `finally` replaces pending `raise`/`return`; `return` inside `finally` runs remaining outer `finally`. On exceptional path, Pia `raise` inside `finally` replaces original `raise`; original is not rethrown. `finally` does **not** catch `panic`, assertion, runtime checks, integer overflow, bounds, allocation, tag/match checks, uncaught `raise`, C failure; no implicit resource reclamation, resumable exceptions, async cleanup. `fail` remains conservatively inferred. Blocos `unsafe` existem para FFI (abaixo); `finally` não captura falhas de runtime nem executa código unsafe implicitamente.

**`errdefer`:** `errdefer:` + indented cleanup block inside current block. Cleanup runs only if remaining current block exits exceptionally through Pia `raise`, rethrow, `raise` replacement incl `finally`, with nested `errdefer` innermost-first + outer order; original rethrows. It does not run on normal completion or `return`, and does not convert runtime checks, `panic`, assertion, allocation, C failure, uncaught `raise` outside generated Pia rethrow, async failure. It does not replace `finally` when cleanup must run on normal + error + `return`; it does not reclaim memory + has no `errdefer mut`. If cleanup itself `raise`, pending original `raise` is replaced; if cleanup `return`, current function returns instead of appended rethrow, matching `try/finally` return replacement. Cleanup checked against current scope + output discarded. No implicit resource reclamation.

### Tipos

```text
unit bool int float str bytes
list[T] option[T] result[T,E]
map[K,V] set[T] array[T]        coleções nativas: literais `{"k": v}`/`{}` (map), `set[a, b]`/`set[]`, `array[1, 2]`/`array[]` (`array`/`set` reservados nessa posição); chaves/elementos de set exigem Eq (função/exn rejeitados); duplicatas: map último-vence na posição da primeira, set mantém primeira ocorrência; operações: `len`, indexação (`array` por int, `map` por chave — chave ausente falha em runtime; `set` não indexável), atribuição por índice em `let mut` (array por int; map só substitui chave existente), `in` (map = chave presente), `for` (map itera chaves), `+` (array concatena, set une, map funde com direita vencendo), `==`/`!=` (set/map sem ordem), `to_str` (`{k: v}`, `{a, b}`, `[1, 2]`; vazios map/set ambos `{}`), clone preserva o tipo; padrões de match sobre coleções nativas não suportados (só `list`); defaults em contrato não codificam os novos literais (fallback `null`); runtime: representação `P_LIST` nomeada ("map"/"set"/"array"), pares de map como tuplas `(K,V)`; `std_map`/`std_set` de biblioteca seguem como aliases sobre `list`
tuple: (T, U, ...)
&'a T / &'a mut T        referências com lifetime declarado (criação `&'a x`/`&'a mut x` sobre variável local (formas elididas `&x`/`&mut x` e anotações `&T`/`&mut T` geram lifetime sintético único por ocorrência, inferido como parâmetro e unificável como curinga com qualquer lifetime); leitura de campo/índice via auto-deref; atribuição de campo/índice e atribuição ao valor inteiro (`*r = v`, desugara para `__set_deref`) só via mut; retorno de ref com lifetime não declarado na assinatura é `E_BORROW`); runtime: ref nomeada "ref" que aliasa a célula da variável referenciada (locals/parâmetros/globais são células `PValue*` no C gerado), então leituras, escritas de campo/índice, `*r = v` e reatribuição da variável original são mutuamente visíveis; refs a variáveis capturadas por closures compartilham a mesma célula da variável original: leituras, escritas e refs dentro e fora da closure são mutuamente visíveis, inclusive mutações posteriores à criação da closure (verificado em `examples/closures.pia` e `examples/refs.pia`). Lifetimes também como argumentos de tipos nomeados genéricos (`Box['a, int]`, decl `record Box['a, T]`): devem ser declarados no enclosing `def`/`fn` (desconhecido -> erro de tipo) e retornar tipo com lifetime não declarado é `E_BORROW`; são fantasmas em runtime (igualdade estrutural de tipos). Leitura do valor inteiro via ref é a expressão unária `*r` (desugara para `__deref`; `**rr` para ref-de-ref; sem isto um ref escalar só era legível via campo/índice auto-deref). O operando de `&` é uma expressão postfixa completa, mas o checker só aceita variável: `&'a t.field` e `&'a xs[i]` são `E_BORROW` ("references require a variable") — não existe ref-para-campo/elemento, nem ponteiro cru (`*T` não é tipo; `*` em posição de expressão é deref, em `*r = v` é atribuição). Visibilidade: escritas através de `&mut` e reatribuição da variável original são visíveis dos dois lados para variáveis locais/parâmetros/globais; variável capturada por closure compartilha a célula com o binding original (sem snapshot: mutações antes/depois da criação da closure são visíveis dos dois lados, inclusive via refs). **Decisão de concorrência (explícita):** capturar variável `let mut` — ou ref `&mut` dela — em closure passada a `spawn`/`spawn_value` compartilha a célula entre threads **sem sincronização automática nem move-analogia**: é o padrão intencional de sinalização entre tasks (ex. `examples/cancel_finally.pia`), e evitar data race sobre a célula é responsabilidade do programador (o checker não impõe captura por valor em `spawn`). Exclusividade entre dois `&mut` de `let` simultâneos para a mesma variável não é verificada pelo checker (proveniência de refs escapáveis não é rastreada); `&mut` durante `borrow` ativo é rejeitado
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

**First-class constructors + builtins:** `let f = Box`, `let f = One`, `let f = Empty`, `let f = Payload`, `let f = ConstructorName` for checked constructors when constructor token stands alone in `let name = ConstructorName`. Registered record + enum + exception constructors; generic + `Some` `Ok` `Err`; applied construction unchanged. Built-in `len`, `clone`, `to_str`, `to_int`, `to_float`, `panic`, `assert`, `declassify`. `print`/`secure_log` são funções de biblioteca importadas de `std_io` (primitivas internas `__print`/`__secure_log`, só resolvidas em `std_io`); sem import, `print` é nome desconhecido. String functions (`trim`, `lower`, `upper`, `starts_with`, `ends_with`, `replace`, `split`, `join`) are ordinary first-class functions when imported from `std_string`. First-class `len` list-only; first-class `to_int` + `to_float` `str`-only; first-class `assert` one-arg; first-class `panic` `str`; no optional first-class `assert`.

**Não inclui:** named args on `fn` + constructors beyond checked `fn`, `None` first-class, constructor disambiguation, constructor capture restrictions, anonymous self-recursion `fn name`, async closures. Assignment to captured `let` rejected; assignment to captured `let mut` allowed. Mutable closure parameters: `fn(mut n: T)` declares assignable params (with optional defaults; also in recursive `let rec` and generic `fn[T]` closures, and when captured by inner closures the shared cell stays assignable); plain params remain immutable (`E_MUTABILITY`); assignment types checked. Top-level `def` parameters are not mutable. No C-exposed raw pointers.


**User-defined generic functions:** `def id[T](value: T) -> T`, `def wrap[T](value:T)->option[T]`. Type params per-function; syntax `def name[T, U](...)`; usage in `list[T]`, `option[T]`, `result[T,U]`, tuples, `T -> U`, return + params; per-call fresh type variables; independent calls; recursion; inference; explicit type annotations; generated-C type erasure; `.piai` `type_params`, rendered `T`; exposure. **Unconstrained scheme** for type params without `:`; unconstrained `T` cannot use operations requiring a checked constraint; per-call type conflicts rejected; duplicate params rejected.

**Minimal checked type constraints:** `def min[T: Ordered](a: T, b: T) -> T`, `def same[T: Eq](a: T, b: T) -> bool`, `def add[T: Num](a: T, b: T) -> T`, `def render[T: Show](value: T) -> str`, `def duplicate[T: Clone](value: T) -> T`. Syntax `T: Ordered`, `T: Eq`, `T: Num`, `T: Show`, `T: Clone`. Known `Ordered`, `Eq`, `Num`, `Show`, `Clone`. `T` satisfying `Ordered` can order `int`, `float`, `str`, `bytes`; checked `a < b`, `a <= b`, `a > b`, `a >= b`; per-call inference + concrete conflicts + `Ordered` conflict + type conflicts + missing + arity + unknown + duplicate; per-call type args checked after inference. Caller `def caller[T: Ordered](...)`, per-call `Ordered`. `Ordered` type args can't be `unit`, `list`, `option`, `result`, tuples, records, enums, functions, `exn`. `Num` checked type args `int`, `float`; per-call `int` + `float` independently but no promotion + no mixed `int` `float` same-T conflict; checked `+`, `-`, `*`, `/`, unary `-`; no `%`, ordering + `Eq` + `Ordered` implication. `Eq` checked type args incl `unit`, `bool`, numeric, `str`, `bytes`, lists, tuples, `option`, `result`, records, enums; `Eq` rejects function values + `exn`; `Ordered` doesn't imply `Eq`. `Show` required for `to_str` on type parameter; `Show` checked concrete type args except function values + `exn`; tested incl `unit`, `bool`, numeric, `str`, `bytes`, lists, tuples, `option`, `result`, records, enums; `Show` rejects function values + `exn`; `Ordered`, `Eq`, `Num` don't imply `Show`. `Clone` checked concrete type args except function values + `exn`; tested incl `unit`, `bool`, numeric, `str`, `bytes`, lists, tuples, `option`, `result`, records, enums; `clone(value)` returns independently recursively cloned value; `Clone` rejects function values + `exn`; `Ordered`, `Eq`, `Num`, `Show` don't imply `Clone`; built-in `Clone` cloning can't be customized. **`where` clauses:** `def min[T](a: T, b: T) -> T where T: Ordered`, `def render_if_same[T](left: T, right: T) -> str where T: Eq, T: Show`. `where` attaches checked `Ordered`, `Eq`, `Num`, `Show`, `Clone` + user-defined trait constraints before `:`. Comma-separated `where T: Kind, U: Kind`; repeated clauses for same `T`, e.g. `where T: Eq, T: Show`; inline `[T: Kind]` + `where T: Eq` can combine; duplicate constraints + duplicate type params rejected; `+` chaining supported in both forms (`[T: Ordered + Eq]`, `where T: Show + Ordered`), expanding to the same constraint lists (propagation, dictionaries and contracts unchanged). `where` is checked at registration + propagation + per-call inference + caller + concrete type args + conflicts + arity + unknown + duplicate. Constraint name unknown + type param unknown rejected. `Clone` on type parameter requires `Clone`; concrete `clone` type args checked; `Clone` conflict + type conflict + arity + unknown + duplicate rejected; per-call inference + caller propagation + generated-C + contract verified. Constraints on generic `def` + closure + trait-method params, and now on record/enum type params (below); not opaque + transparent alias + exception; full typeclass features; constraint alternatives; variance; higher-kinded. `.piai` emits `type_param_constraints` + `type_params` for functions and per type. **Record/enum type constraints:** `record Box[T] where T: Show:`, `enum Maybe[T: Show + Eq]:` (bracket and `where` forms, `+` chaining, comma-separated repeated clauses, constraint args with arity checking, user traits via import aliases). Validated after trait registration (`E_TYPE_CONSTRAINT` unknown/duplicate/unknown-parameter, `E_TYPE_ARITY`): enforced at direct constructor calls (concrete type args checked; generic callers propagate through their own declared constraints for named type parameters; still-undetermined fresh constructor args are deferred to the surrounding unification, e.g. payload-free `Nothing` fixed by an annotation), at the definition for field/payload instantiations of constrained types, and in generic `def` signatures (parameter/return/constraint-arg types). Field access and pattern matching do not recheck (values already passed construction). Constructor used as a function value is not rechecked (synthetic-closure representation). Contracts render per-type `type_param_constraints` and the loader reconstructs them, so enforcement crosses `.piai` boundaries.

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

**Remaining checked trait restrictions:** generic associated types (GATs) implemented (`type Item[U]` in traits, `type Item[U] = list[U]` in impls, projections `Self::Item[U]`/`X::Item[U]` resolved as named applications and expanded through impl associated types at impl validation and trait-method calls; GAT defaults substitute per-assoc parameter environments; runtime dictionary associated-type registration records the base associated type); associated type defaults implemented (`type Item = T`/`= Self` in the trait, resolved in the trait environment and substituted with impl target/trait args/provided associated types when an impl omits it; contracts render `associated_types:[{name,default}]`); no associated-type constraints; no trait-level associated type aliases; no fully-qualified `<X as Container>::Item`; no projections on concrete receiver types; no `Self::Item` outside checked trait scope; no associated type projections on unconstrained + wrong-trait + unknown-name type params; generic trait methods implemented (`def m[U](value: Self, src: U) -> U` in traits and impls — impl type parameters must match the trait method's by name, checked per call with fresh inference variables, dispatch forwards to the erased generic impl function; method type-parameter constraints implemented (`[U: Ordered]`, `where U: Trait` — impl constraints must match the trait method's after substitution, checked at call sites against inferred types, dictionary arguments for method constraints are appended at trait calls and forwarded by dispatch stubs, checked-kind keys are collected from trait dispatch call sites too; constraint arguments mentioning `Self`/trait type parameters are rejected at trait registration for dispatch-count alignment); trait method defaults implemented (`def m(value: Self) -> T:` + indented body in the trait; an impl omitting the method synthesizes it from the default with Self/trait-param/associated type expressions substituted, checked as the generated impl function in the impl's context; contracts encode default bodies over the reconstructible statement subset (`has_default_body`/`default_body`), otherwise null and the method is required again for contract-only impls); supertraits implemented via `trait Sub[T] extends Super[T]:` (multiple supertraits allowed; resolution in the trait's own parameter/Self/associated environment, cycle detection `E_TRAIT_SUPERTRAIT_CYCLE`, unknown `E_TRAIT_UNKNOWN`, arity `E_TYPE_ARITY`; constraint propagation: `where X: Sub` satisfies `Super` constraints with substituted args including inference matching; dictionary requirements expand transitively over supertraits and dispatch generation consumes expanded requirements; impls of a subtrait require matching supertrait impls for the same target `E_TRAIT_IMPL_MISSING_SUPERTRAIT`; contract renders `supertraits:[{name,type_args}]` and the loader reconstructs them; checked kinds (`Ordered` etc.) cannot be supertraits); no `Self` type args; no customization of checked `Ordered`, `Eq`, `Num`, `Show`, `Clone`; `+` chaining implemented in bracket and `where` forms; no constraint alternatives; specialization implemented (below); impl header constraints (`impl[T: Show] ...`/`where T: Eq`) are selection applicability conditions (unsatisfied candidates are skipped for concrete receivers; when the instantiated param type is still a type variable of the caller, the constraint is a propagation obligation — the caller must declare it or the trait call is `E_TYPE_CONSTRAINT`; impl bodies are checked without them); coherence: two implementations with the same trait and alpha-equivalent target/trait-argument patterns (impl type-parameter names canonicalized) are rejected (`E_TRAIT_IMPL_DUPLICATE`) across the whole compilation — including cross-module (trait names resolve through import aliases in impls, `where` constraints and supertraits) and against contract-loaded synthetic impls; there is no orphan rule (a module may implement an imported trait for an imported or local type) overlapping generic/concrete impls coexist as specializations (below); type declarations for records/enums carry `where`/bracket constraints (above); generic closures implemented (`fn[T](...)`/`fn[T: Show](...)` with `where` — bodies check in their own scheme with enclosing parameters visible, calls freshen per call, check constraints and append dictionary arguments through the innermost call (including through named-argument wrappers); converted closures gain dictionary parameters after declared ones; partial application of constrained generic closures is rejected); no external trait registration API; no implementations on bare type-parameter targets + unsupported targets incl `option`, `result`, function, `exn` (generic targets like `list[T]`/`Box[T]` allowed with a declared impl binder); concrete target implementations incl `list`, tuple + named + unparameterized concrete + `list[int]`, `list[str]`, `(int,int)`; no implementations on `option[int]`, result targets; no implicit conversions; no named trait method args; no full trait type-arg inference; no checked-kind customization beyond checked-kind dispatch; no per-type monomorphization of checked Pia source; per-type concrete dispatch entries generated; no checked-kind dictionary sharing beyond key forwarding + generated concrete dispatch; no full typeclass runtime dictionary sharing; no runtime dictionaries on unsupported targets; no full typeclass `where`. **Checked `where` + trait constraints apply to generic `def`s, generic closures, trait methods, and record/enum type parameters.**

**User-defined generic records + enums:** `record Box[T]: value: T`, `enum Choice[T]: Empty One(T) Named(value: T, label: str)`. `record Name[T, U]`, `enum Name[T, U]`; type params in fields + payloads incl nested `list[T]`, `option[T]`, `result[T,E]`, tuples, `T -> U`, `Name[T]`, recursive `Name[T]`; per-construction + per-match + per-field fresh inference; independent type args; conflicts + unknown + duplicate + missing + type-arity rejected; positional + named construction + matching; shared OR; recursive exhaustiveness; field + nested field + field assignment; type-param names duplicate rejected; construction + matching inside user-defined generic functions; generated-C type erasure; `.piai` `type_params`, rendered `T`, constructor fields; exposure. Concrete fields + concrete defaults supported; defaults on fields whose type mentions type params rejected. **Generic exceptions:** `exception Box[T](value: T, label: str)`, `exception One[T](T)`. Type params in payloads incl nested types; per-construction + per-match independent type vars; payload + named matching + shared OR + conflicts + duplicate + missing + unknown rejected; output `exn`, generated-C type erasure. Construction + matching inside generic functions. Named construction requires all payloads named. **Não** inclui generic constructor `Box[T](...)` syntax; full typeclass features; variance; higher-kinded types; generic constructors `Constructor[T](...)` separate syntax; generic async; type-level computation; named type args `id[int](...)`. Fora do perfil: async, spawn runtime, borrow checking completo (linearidade mínima via `#[linear]`, acima).

## Biblioteca Pia em `stdlib`

Preferir libraries Pia puras sobre novos builtins core; fronteira core/biblioteca em `docs/CORE.md`, pacotes futuros em `docs/PACKAGES.md` (especificação, não implementado). `std_list`, `std_string`, `std_path`, `std_math`, `std_option`, `std_result`, `std_set`, `std_map`, `std_io`, `std_fs`, `std_env`, `std_time`, `std_rng`, `std_json`, `std_net`, `std_crypto`, `std_security`, `std_html`, `std_sql`, `std_process`, exposed APIs, type restrictions e resolução documentados em `stdlib/README.md`. Módulos locais prevalecem; `PIA_STDLIB`; installed shared Pia libraries; `dune install`. No compiler core change required for feature-level additions.

## Biblioteca padrão

Builtins core (primitivas): `len`, `clone`, `to_str`, `to_int`, `to_float`, `panic`, `assert`, `declassify`. `print`/`secure_log`/`read_line` são biblioteca (`std_io`, import explícito) sobre as primitivas internas `__print`/`__secure_log`/`__read_line`. Primitivas gated adicionais, chamadas diretas apenas dentro do módulo-biblioteca dono (gate por nome de módulo; fora dele, `E_TYPE_UNKNOWN` com hint de import): `__read_file`/`__write_file` em `std_fs` (`read_file -> result[str,str]`, `write_file -> result[unit,str]`, cap/efeito `fs`), `__get_env` em `std_env` (`get_env -> option[str]`, `env`), `__now` em `std_time` (`now_unix -> int`, segundos desde a época, `time`), `__random_int` em `std_rng` (`random_int(min,max) -> int` inclusivo; `/dev/urandom`, falha fechada quando a fonte de aleatoriedade está indisponível (sem fallback), `rng`), `__tcp_connect`/`__tcp_listen`/`__tcp_accept`/`__tcp_send`/`__tcp_recv`/`__tcp_close`/`__tcp_local_port` em `std_net` (sockets TCP cliente/servidor; descritor inteiro rastreado pelo runtime — uso após `close` ou descritor estranho é `Err`, timeouts de connect/IO limitados, falhas esperadas como `Err(strerror)`, cap/efeito `net`; cliente HTTP/1.1 `http://` apenas, sem TLS, construído em Pia sobre as primitivas), `__sha256`/`__hmac_sha256`/`__pbkdf2_sha256`/`__chacha20_poly1305_encrypt`/`__chacha20_poly1305_decrypt` em `std_crypto` (SHA-256/HMAC/PBKDF2/ChaCha20-Poly1305 RFC 8439 no runtime; chave/nonce curtos e falha de autenticação como `Err` sem liberar plaintext, cap/efeito `crypto`) e `__random_bytes` em `std_crypto` (bytes de `/dev/urandom`, falha fechada, `rng`). Primitivas adicionais no mesmo modelo gated: `__try_parse_int`/`__try_parse_float` em `std_string` (`try_parse_int -> option[int]`, `try_parse_float -> option[float]`; mesma gramática de `to_int`/`to_float`, mas entrada inválida/fora de faixa vira `None` em vez de abortar o processo; puras, sem cap/efeito), `__now_monotonic_ms`/`__sleep_ms` em `std_time` (`now_monotonic_ms -> int`, `sleep_ms(int) -> unit`, cap/efeito `time`, privilégios `time.read`/`time.sleep`; `std_time` também expõe `DateTime`, `unix_to_utc` (conversão civil UTC proleptica, válida para timestamps negativos) e `format_iso_utc` em Pia pura), `__eprint`/`__read_all` em `std_io` (`eprint[T]` escreve em stderr com as mesmas regras de sink confidencial de `print`, privilégio `stdio.print`; `read_all -> str` lê stdin até EOF com o mesmo limite de 64 MiB da leitura de arquivos, `stdio.read`), `__file_exists`/`__is_dir`/`__list_dir`/`__read_file_bytes`/`__file_stat` (leitura, `filesystem.read`) e `__make_dir`/`__remove_path`/`__rename_path`/`__append_file` (escrita, `filesystem.write`) em `std_fs` (`exists`/`is_dir -> bool`; `list_dir -> result[list[str],str]`; `read_bytes -> result[bytes,str]`; `stat -> result[FileInfo,str]` com record `FileInfo{size,is_dir,modified_unix_ms}`; falhas esperadas como `Err(strerror)`, path com NUL embutido é `Err`/`false`, nunca truncado) e `__run_capture` em `std_process` (`run_capture(ShellCommand) -> result[CaptureResult,str]` com record `CaptureResult{status,stdout}`; fork+pipe+execvp sem shell, stderr herdado, erro de spawn via pipe close-on-exec vira `Err`, status 128+sinal para filho morto por sinal, saída capturada limitada a 64 MiB, privilégio `process.exec`). `std_cli` é biblioteca Pia pura sobre `list[str]`: `flag_value` (`--k=v`/`--k v`/`-k`, para no separador `--`), `has_flag`, `positionals` (após `--` tudo é posicional; valor de flag separada por espaço também aparece em `positionals`) e `help_requested`. Primitivas adicionais de rede/cliente: `__udp_bind`/`__udp_send_to`/`__udp_recv_from`/`__udp_close` em `std_net` (UDP sem conexão; `udp_bind(0)` escolhe porta efêmera; `udp_recv_from` devolve `(dados, host, porta)` com truncamento no tamanho pedido; privilégio `net.udp`), `__set_sock_timeout` (`set_timeout(socket, ms)`; 0 desliga o timeout de 30s padrão; `net.timeout`), `__tls_connect`/`__tls_send`/`__tls_recv`/`__tls_close`/`__tls_listen`/`__tls_accept` (TLS via libssl carregada por `dlopen`, sem dependência de link e sem verificação de certificado configurada — canal criptografado não autenticado; `net.tls`; wrappers `TlsSocket`/`TlsListener`, `https_get`/`https_post`/`https_request`, `https_serve`). Primitivas de banco: `__sql_exec`/`__sql_query` em `std_sql` (SQLite via `dlopen` de libsqlite3; `execute` devolve linhas afetadas, `query` devolve células TEXT com NULL → `""`; parâmetros `list[str]` ligados como TEXT com contagem validada; privilégio `db.execute`, cap `db`). Primitivas de crypto estendidas: `__argon2id` (libsodium `crypto_pwhash` via `dlopen`; `crypto.kdf`), `__ed25519_public`/`__ed25519_sign`/`__ed25519_verify` e `__x25519_public`/`__x25519_shared` (EVP do libcrypto via `dlopen`, APIs one-shot `EVP_DigestSign`/`EVP_DigestVerify`; `crypto.sign`), `__sha256_new`/`__sha256_update`/`__sha256_final` (SHA-256 incremental; `crypto.hash`) e `__aead_enc_new`/`__aead_dec_new`/`__aead_stream_update`/`__aead_enc_final`/`__aead_dec_final` (ChaCha20-Poly1305 incremental byte-idêntico ao one-shot; decrypt stream libera plaintext antes da verificação da tag no final — verificar antes de confiar; `crypto.encrypt`/`crypto.decrypt`), `__wipe_buffer` (`wipe_text`/`wipe_bytes`: zera o buffer no lugar; `let` literal pode ser substituído pelo compilador, caso em que o wipe atinge o temporário). Sem a biblioteca opcional, primitivas retornam `Err` (verify retorna `false`). Primitivas de rótulo `__secret_wrap`/`__untrusted_wrap`/`__tenant_wrap`/`__trusted_wrap` em `std_security` (identidade em runtime; os rótulos são tipos do checker — ver IFC tipado). Primitivas de sink `__html_escape` (`std_html`), `__sql_template` (`std_sql`), `__shell_command`/`__exec_argv` (`std_process`, cap/efeito `process`), `__trust_url`/`__url_trusted_text` (`std_net`), `__file_path_safe` (`std_path`) e `__file_path_text` (`std_fs`) são os únicos construtores dos tipos sink opacos `SafeHtml`/`TrustedSqlString`/`ShellCommand`/`UrlTrusted`/`FilePathSafe` (representações str/list[str] apagadas no runtime). `std_json` é biblioteca Pia pura (parser/serializador JSON) sem primitivas novas. Leitura retorna `Err(strerror)` em falha esperada; NUL embutido em path/nome é erro fatal de runtime; `__read_line` devolve `Some` da linha sem `\n`/`\r` final, `None` só em EOF sem caracteres. Statement `assert <condição>` (e `assert <condição>, <mensagem>`) existe como açúcar de statement para a chamada ao builtin `assert`; a forma parentetizada `assert(...)` é a chamada comum. `print`/`secure_log`, `panic`/`assert`, `declassify` restrições acima; somente `print`, `secure_log`, `panic`, `assert` recebem verificação transitiva automática listada. Algoritmos `starts_with`, `ends_with`, `trim`, `lower`, `upper`, `replace`, `split`, `join` são funções da biblioteca `std_string` (fonte Pia pura, import explícito, verificadas como funções comuns, sem caps/efeitos); semântica preservada da implementação anterior em C: `replace`/`split` rejeitam separador vazio via `panic`, replace left-to-right não sobreposto, `split` preserva segmentos vazios inclusive o final, case conversion + trim ASCII (espaço, `\t`, `\n`, `\r`, `\x0b`, `\x0c`), sem locale/Unicode normalization. Strings preservam comprimento + NUL.

## Semântica

- left-to-right em expressões/argumentos; `and`/`or` short-circuit; `if`/`elif` só avalia branch escolhido; `elif` só avalia condição se anterior false; `match` em ordem; guard só após pattern; defaults verificados; argumentos nomeados/posicionais reordenados; recursão.
- avaliação left-to-right + construction; output evaluation order testado.
- `raise`, `panic`, `assert`; `try/case` captura `raise`, não runtime checks; runtime checks para bounds, divisão por zero, integer overflow, tags, match, alocação; uncaught `raise`, `panic`, assertion + runtime checks abortam; `fail` em efeitos não implica captura.

### Módulos

`Exposed(m)` = `#[expose]`, ou itens com `expose(all)`/`expose(*)`, + confirmação,, ou vazio. inside sees internal + exposed; outside exposed. `_name` não concede nem remove exposição. `#[expose]` names verificados; duplicatas. Construtores/campos conforme checker. Funções/tipos/valores/exceções. Tipo privado em assinatura pública (`E_TYPE_SIGNATURE_PRIVATE`); construtor não exposto (`E_CONSTRUCTOR_UNEXPOSED`); `E_IMPORT_UNEXPOSED`, `E_IMPORT_UNKNOWN_MODULE`, `E_IMPORT_UNKNOWN_NAME`, `E_EXPOSE_UNKNOWN`, `E_EXPOSE_DUPLICATE`. Contrato `.piai` emite fields/constructors verificados do tipo exposto. `print(secret-derived)` só rejeita flows comprovados.

`unseal=m|*`; `release` rejeita `unseal`, `legacy`, `dev_only`, expose all/* quando aplicável. `no_expose_all`, `no_expose_all_in_release`. `eval`/`exec` proibidos. `no_dynamic_eval`. `unseal` não edita fonte, não cria trust, não persiste contrato release. 

### Capacidades

Caps: `fs`, `net`, `rng`, `db`, `env`, `stdio`, `time`, `plugin`, `crypto`, `process`, `unsafe`, `root_capability`. With types: `Fs`, `Net`, `Rng`, `Db`, `Env`, `Stdio`, `Time`, `Plugin`, `Crypto`, `Process`, `Unsafe`, `RootCapability`.

```text
CapReq(f) ⊆ CapMod(m), se módulo tem envelope
CapFun(f) ⊆ CapMod(m), se função tem #[cap] e módulo tem envelope
CapReq(f) ⊆ CapCaller(caller) ∪ with, se checking ativo
```

Checking ativo quando módulo/função/caller `#[cap]` ou `no_ambient_capabilities`, e **sempre em strict mode** (ver §Profile estrito abaixo). Função sem `#[cap]` herda permissão; contrato emite `CapReq`, não `CapMod`. `with` adiciona caller caps. As primitivas privilegiadas (`fs`/`env`/`time`/`rng`/`stdio`) só são chamáveis pelos módulos `std_*` donos; consumidores veem apenas os wrappers públicos com caps/efeitos inferidos transitivamente (o gating interno exige proveniência além do nome: o arquivo do módulo precisa estar sob um root de stdlib (`…/stdlib/<módulo>.pia` ou `…/share/pia/<módulo>.pia`) — um arquivo local chamado `std_crypto.pia` fora desses roots não alcança as primitivas; roots de stdlib continuam sendo parte do TCB do build). Não há `RootCapability` derivation, linearity, attenuation checks, runtime grants nem ambient authority enforcement em todo perfil. **FFI isolado, sem ponteiros crus:** não existe tipo ponteiro na linguagem principal — interoperabilidade resolve-se numa **camada privilegiada e isolada**: declarações `extern def nome(params) -> ret` (ABI `PValue`; símbolo = nome, ou `#[extern(simbolo)]`; sem corpo, sem type params -> `E_FFI`) só são registradas em módulo que declara `#[privileges(ffi.native)]` no nível do módulo (arquivo-biblioteca ou `module UnsafeFFI:` aninhado); fora dessa camada, `extern` é rejeitado (`E_FFI`). Dentro da camada, chamadas diretas só dentro de `with unsafe: Unsafe:` (lexical; fora -> `E_UNSAFE`); usar extern como valor (first-class) é rejeitado mesmo dentro do bloco; a API exposta são **wrappers seguros** sem `unsafe` para o caller (que passam a requerer `ffi.native` por inferência transitiva quando o caller declara privilégios). Caps/efeitos `unsafe` e privilégio `ffi.native` são padrão para `extern` (alias legado `unsafe.ffi` normalizado). Memória externa fica **atrás de handles opacos** (`opaque` não forjável fora do módulo de declaração; construção só via retorno de função da camada FFI, ex. alloc/free nativos embrulhados por wrappers validados): o lado C pode usar ponteiros internamente sobre a ABI `PValue`, mas nenhum ponteiro, endereço ou representação crua atravessa para o código Pia comum. Símbolos `extern` são resolvidos no link: `pia build|run --c-file <arquivo.c>` (repetível, também `--c-file=<arquivo>`) compila e linka C do usuário junto ao programa gerado — é assim que wrappers para bibliotecas novas entram (o conteúdo dos arquivos entra no fingerprint do cache por hash; combinar com `--object` é `E_BUILD`); sem a flag, só ligam símbolos definidos no runtime. Contratos carregam `extern` + `ffi.native` por função e `module_privileges` do módulo, e o loader reconstrói a declaração (só o schema 0.1 é aceito), então a fronteira atravessa `.piai`. Sem serialização segura de valores unsafe/handles opacos (já rejeitados em `serialize`), sem `unsafe` expressions além do bloco `with`. **Ownership mínimo (`#[linear]`):** records/enums/opaque com `#[linear]` têm variáveis (params, `let`, bindings de padrão) rastreadas por nome no checker: exatamente um uso-move por binding (`E_LINEAR` no segundo uso, no shadow antes do uso, no valor nunca usado ao fim da função - incluindo params - e em qualquer uso dentro de loops; `let mut` reatribuído revive a obrigação). Empréstimos observacionais não contam: `clone(x)`, `len(x)`, `to_str(x)`, `print(x)` e `x == y`/`!=` com variável direta. Tracking flow-sensitive por binding (frames de escopo com restauração de shadow): `if`/`match`/condicional/`and`-`or` fazem join de caminhos (movido em todos -> movido; em alguns -> parcial, rejeitado no uso/drop com `E_LINEAR`); bindings de bloco são validados ao sair do bloco; `try` usa join conservador corpo/entrada/casos. Limitações restantes: contagem por nome dentro do frame (captura por closure resolvida pelo binding visível; capturas contam como um uso mesmo se a closure for chamada várias vezes); linearidade só para variáveis cujo tipo é diretamente o tipo `#[linear]` (elementos de listas/genéricos não rastreados); `#[linear]` em funções é rejeitado. Sem mudança de runtime/GC. **Borrow lexical:** `borrow x:` + bloco indented - referências à variável dentro do bloco contam como empréstimos (leituras repetidas e em loops permitidas, sem consumir); mover continua sendo necessário exatamente uma vez fora (ou via `clone` etc.); borrow de nome desconhecido é `E_LINEAR`; codegen emite só o corpo. Limitação: tracking por nome (shadow interno do mesmo nome herda o modo borrow até o fim do bloco). **Borrow nomeado/mutável:** `borrow mut x as nome:` (modo mut + nome de região opcional) permite atribuições à variável e seus campos mesmo sem `let mut`, sem consumir o move (ainda obrigatório exatamente uma vez fora); `borrow` simples segue somente-leitura (atribuição -> `E_MUTABILITY`). Disciplina: mut dentro de qualquer borrow ativo da mesma variável é rejeitado, shared dentro de mut é permitido, nomes de região ativos são únicos, e emprestar variável já movida/parcial é rejeitado (`E_LINEAR`). **Lifetimes tipados:** params `'a` declarados no binder de `def`/`fn`/`impl` (`def f['a, T](...)`, duplicados ou com constraints de tipo rejeitados com `E_BORROW`) podem ser usados como região `borrow x as 'a:` (nome não declarado -> `E_BORROW`). **Bounds de ordem** `'a: 'b` no binder ou em `where` (os dois lifetimes declarados no mesmo binder; alvo desconhecido ou não-lifetime -> `E_BORROW`; transitivos, ciclos = equivalência): uma ref pode encurtar para qualquer lifetime que ela sobrevive — criação de `&'short x` dentro de `borrow x as 'long:` (antes exigia igualdade), retorno/atribuição/`let` anotado e argumentos de chamada aceitam `&'long` onde `&'short` é esperado quando o bound está declarado. O encurtamento vale recursivamente para argumentos lifetime de tipos nomeados/estruturais (`Box['long, T]` -> `Box['short, T]`); em retorno/atribuição/`let` anotado, lifetime declarado divergente sem bound é `E_BORROW` (em argumentos de chamada, o lifetime do callee é instanciado por unificação). Bounds em headers de `impl` são validados, armazenados e renderizados no contrato de impls (`lifetime_params`/`lifetime_bounds`, reconstruídos pelo loader). **Inferência de assinatura:** lifetimes que aparecem como cabeça de ref (`&'a`) nas anotações de parâmetros/retorno de `def`/`fn`/métodos de trait (e nos dois lados de um método impl) são inferidos como parâmetros quando ausentes do binder, assim como átomos nus no target/argumentos de trait de um `impl` sem binder; extremos de bounds nunca inferem (precisam estar declarados ou inferidos das anotações); lifetimes usados só no corpo também inferem por varredura da AST do corpo (`&'a x`/`&'a mut x`, `borrow x as 'a:`, cabeças de ref em anotações de `let`) em `def`/`fn`/métodos de trait (defaults) e métodos de impl (lista efetiva por nome), sem descer em closures aninhadas (cada closure infere os seus); átomos nus inferem em campos/payloads de declarações de tipo e em anotações de `let` no corpo (não contam na aridade registrada do tipo — valem como fantasmas locais da declaração), e átomos nus em anotações de assinatura (`Box['zzz, T]` em parâmetro inferem o lifetime); closures criadas dentro de região tipada que referenciam a variável emprestada não podem escapar via `return`, atribuição, escrita em campos/índices, `spawn`/`spawn_value` ou `send` (`E_BORROW`); regiões sem lifetime mantêm a semântica anterior. Contratos carregam `lifetime_params` por função (o loader os reparte dos type params; corpos não são transferidos). Métodos de trait aceitam lifetimes no binder (`def m['a: 'b, 'b](value: Self, ...)`: duplicados/third-party constraints -> `E_BORROW`); impls devem declarar os mesmos parâmetros (por nome, como type params de método) e um superconjunto dos bounds do método (`E_TRAIT_METHOD`); dispatch encurta refs ao longo dos bounds do método combinados com os do caller; contratos renderizam `lifetime_params`/`lifetime_bounds` por método de trait. **Serialização segura mínima:** `serialize(value) -> str`/`deserialize(text) -> option[T]` com formato textual etiquetado (primitivos, list/array/set/map, tuple, option/result, records/enums por nome+campos/payloads) e validação contra schema do tipo em runtime (malformado ou tipo divergente -> `None`, nunca valor forjado). Rejeitados estaticamente (`E_SERIALIZE`): tipos `#[data(secret)]` (inclusive aninhados), `#[linear]`, `opaque` (handles FFI), funções, `exn`, dicionários, parâmetros de tipo genéricos sem tipo concreto e tipos não nomeados desconhecidos; `deserialize` exige tipo determinável (anotação ou uso que ligue o tipo - checagem adiada ao fim da função). Sem serialização de valores `secret` derivados via `#[data]` em campos (rejeição recursiva pelo tipo do campo). Writer sempre emite a forma `$enum` (schemas option/result também aceitam as formas legadas `$some`/$none`/`$ok`/`$err`), então enum cases chamados `Some`/`None`/`Ok`/`Err` fazem round-trip via deserialize (constrói-los na fonte usa a forma qualificada `Tipo.Some(...)`/`case Tipo.Some(v):` (desambiguação por tipo, também cross-module via tipo importado); floats não-finitos falham em runtime; schema usa nome curto do record.

### Privilégios

`#[privileges(...)]` refina caps/efeitos em operações nomeadas com parâmetros limitados, declarado em três níveis — biblioteca/arquivo (topo do `.pia`), módulo aninhado (`module Nome:`) e função — mais valores de topo. Exemplo completo em `examples/privileges.pia`:

```pia
module FileSystem:
    #[privileges(filesystem.read, filesystem.write(max_bytes=1048576))]
    from std_fs import read_file, write_file

    #[privileges(filesystem.read, filesystem.write(max_bytes=4096))]
    def update_config(path: str, content: str) -> result[unit, str]:
        return write_file(path, content)
```

Catálogo (cada entrada mapeia para uma primitiva gated existente; `filesystem.*` expande o domínio; `domain.*`/`domain` sem parâmetros = todas as operações do domínio sem limite):

```text
filesystem.read(max_bytes?, paths?)         __read_file        fs
filesystem.write(max_bytes?, paths?)        __write_file       fs
net.connect(hosts?)                         __tcp_connect      net
net.listen(hosts?, ports?)                  __tcp_listen       net
net.accept / net.close / net.local_port     __tcp_*            net
net.send(max_bytes?) / net.recv(max_bytes?) __tcp_send/recv    net
net.udp(hosts?, max_bytes?)               __udp_*            net
net.tls(max_bytes?)                       __tls_*            net
net.timeout                               __set_sock_timeout/__poll_readable  net
env.read(names?)                            __get_env          env
stdio.print(max_bytes?) / stdio.read(max_bytes?)  __print/__secure_log, __read_line  stdio
time.read                                   __now              time
rng.int(min?, max?) / rng.bytes(max_bytes?) __random_int/__random_bytes  rng
crypto.hash / crypto.mac / crypto.kdf(max_iterations?) / crypto.encrypt(max_bytes?) / crypto.decrypt(max_bytes?) / crypto.sign / crypto.verify / crypto.key_exchange  crypto
process.exec(commands?)                     __exec_argv        process
ffi.native                                  extern def         unsafe
```

Semântica (verificação só quando declarado no nível aplicável, como caps/efeitos; `#[privileges()]` vazio proíbe tudo):

```text
PrivFun(f) ⊆ PrivMod(m)          narrowing: função só estreita o teto do módulo (bounds menores, operações omitidas herdam o teto; parâmetro limitado no teto e ausente na declaração = widening, rejeitado)
PrivMod(inner) ⊆ PrivLib(outer)  cadeias de módulos aninhados estreitam o arquivo/biblioteca
PrivReq(f) ⊆ PrivDecl(f)         uso inferido (transitivo) coberto pela declaração efetiva (função, senão módulo/biblioteca mais próximo declarado)
PrivReq(callee) ⊆ PrivCaller ∪ with(cap)   caller check por chamada; `with fs: Fs:` concede o domínio inteiro sem limite dentro do bloco
```

Parâmetros são validados estritamente: nome desconhecido (`E_PRIVILEGE_UNKNOWN`), parâmetro desconhecido/duplicado/tipo errado (`E_PRIVILEGE_PARAM`), valor fora do domínio (`E_PRIVILEGE_VALUE`, ex. `max_bytes=0`, `rng.int(min>max)`), privilégio duplicado na mesma declaração (`E_PRIVILEGE_DUPLICATE`). Declaração contraditória com `#[cap]`/`#[effect]` declarados no mesmo item é `E_PRIVILEGE_CONFLICT` (cada privilégio implica sua cap/efeito). Funções `extern` ganham `ffi.native` por padrão (alias legado `unsafe.ffi` é normalizado para `ffi.native`) — ver §FFI isolado abaixo. Valores de topo e módulos da stdlib (`std_fs`, `std_net`, …) declaram seus privilégios de módulo.

Checks de literais (`E_PRIVILEGE_LIMIT`): argumentos estaticamente conhecidos devem caber nos bounds declarados do caller — tamanho de literal/concat/`f"..."` de literais vs `max_bytes` (`write_file`, `tcp_send`, `print`), nome literal vs `env.read(names=[...])`, host/porta literais vs `net.*`, inteiro literal vs `net.recv`/`rng.bytes`/`crypto.kdf(max_iterations)`, faixa de `rng.int(min/max)`, argv0 literal vs `process.exec(commands=[...])` (incl. `std_process.command`), path literal vs `filesystem.read/write(paths=[...])` (escopos decidíveis: path exato relativo ou `prefix/**`; sem `..`, absolutos ou wildcards além do `**` final — gramática inválida é `E_PRIVILEGE_VALUE`; o literal do argumento é normalizado lexicalmente antes do match — `data/../secret` compara como `secret` e caminhos absolutos não casam com nenhum escopo relativo, nem `**`). Narrowing/grants comparam escopos por contenção (`data/**` cobre `data/out.txt` e `data/sub/**`, não o contrário). Grants `[permissions.<dep>]` com escopos string preenchem o parâmetro `paths` quando a dependência o declara.

Limites honestos: bounds sobre valores dinâmicos são obrigação declarada do escopo que os declara. A inferência transitiva agora carrega os bounds *declarados* pelos callees (merge de união na saturação) e cada função é checada contra sua declaração efetiva — declarar `max_bytes=1024` chamando (direto ou via helper sem declaração) um callee declarado com `max_bytes=4096` é rejeitado (`E_PRIVILEGE_MISSING_CALLER`); o que a inferência não pode provar é o tamanho de um valor dinâmico passado a uma primitiva, verificado apenas para literais no escopo que chama. Enforcement em runtime existe apenas na forma de grants do host: com `PIA_GRANTS` não-vazio no ambiente, as primitivas gated negam (falha fatal de runtime) operações fora dos grants configurados — `filesystem.read/write` por path (ambos os endpoints no rename), `env.read` por nome, `net.connect`/`net.tls`/`net.udp` por host, `net.listen` por host, `process.exec` por programa e `db.execute` por path do banco; sem a variável (ou vazia), nenhuma checagem de runtime é feita e só o sistema compile-time se aplica. Verbos de grant são os nomes de privilégio (`fs.` é aceito como alias de `filesystem.`). `FilePathSafe` via `std_path.confine` segue resolvendo em runtime o prefixo existente do path e do root com `realpath` (segue symlinks) e rejeita alvo resolvido fora do root resolvido; o restante da cauda inexistente é lexical.

Contrato `.piai` schema 0.1 (tipos como objetos JSON estruturados, assinatura sobre renderização canônica; a linguagem nunca foi lançada com outro número de schema e só o 0.1 é aceito): módulo carrega `module_privileges` (objetos `{name, params:[{name, value:{kind, value}}]}`, `null` quando não declarado; entrada ou parâmetro malformado rejeita o contrato inteiro — bounds nunca são descartados silenciosamente); cada função carregada `privileges` + `caller_required_privileges` (declarados, senão inferidos) e `module_privilege_ceiling`. O loader reconstrói os atributos sintéticos, então bounds atravessam a fronteira de compilação separada. Grants de biblioteca em `pia.toml`: verbos de `[permissions.<dep>]` aceitam nome completo (`filesystem.write`), legado `fs.write`, domínio (`filesystem`) ou entrada limitada (`"filesystem.write(max_bytes=4096)"`); escopos string preenchem parâmetros `names`/`hosts`/`commands` requeridos (`E_PRIVILEGE_NOT_GRANTED`).

### Efeitos

```text
EffectReal(f) ⊆ EffectMod(m), se módulo
EffectReal(f) ⊆ EffectCaller(caller), se caller
EffectFun(f), if explicit, restricts
pure = ∅
```

Checking ativo quando módulo/função `#[effect]`, e **sempre em strict mode**. `pure` significa exatamente isto: nenhum efeito do conjunto inferível (IO/fs/net/…); mutação (`let mut`, células capturadas, campos/listas) **não** é um efeito declarado — uma função `pure` pode mutar estado local/capturado, só não pode tocar o mundo externo gated. `std_io.print`/`secure_log`/`read_line` (via primitivas): `stdio`; `std_fs`: `fs`; `std_env`: `env`; `std_time`: `time`; `std_rng`: `rng`; `std_net`: `net`; `std_crypto`: `crypto` (`random_bytes`: `rng`); `std_process`: `process` (`run`); `panic`/`assert`: `fail`. Transitive inference. Spawn roda em threads reais por padrão (ADR 0004 adendo: GC sob mutex com marcação incremental em safepoints (alocação/back-edges/entradas de função), barreiras de escrita nas stores de células geradas e nos setters do runtime (`pia_field_set`/`pia_index_set`/`pia_set_deref`, construtores e filas de canal) sombreando referências guardadas em blocos já escaneados, e snapshot no início do ciclo por captura de registradores via sinal SIGUSR2 sobre registro dinâmico de workers (slots individuais estáveis alocados sob demanda, sem teto de threads registradas) tirado sob lock, com geração por slot (registrantes tardios fora do ciclo por construção; slot reutilizado nunca é escaneado com a stack alheia; workers não estacionam e stacks/registradores capturados são semeados com mutadores rodando) e término concorrente sem estacionar workers: blocos inalcançáveis entram em quarentena por um ciclo e só são liberados no seguinte se permanecerem inalcançados (barreiras/snapshot os ressuscitam); `pia_exn_top` thread-local; tarefas/canais com mutexes (com backpressure opcional via `channel_with_capacity(n)`: `send` bloqueia com o canal cheio — condvar no paralelo, drenagem de tasks no cooperativo com erro de deadlock; tasks detachadas aguardam pelo flag de conclusão sinalizado na condvar de wakeup, sem leak de threads não aguardadas); `PIA_COOPERATIVE=1` volta ao modo FIFO cooperativo na thread principal): `spawn(thunk) -> int`, `spawn_value(thunk) -> future[T]`, `await(future) -> T` (idempotente, faz join) e `block_on(id)` (join do id); `spawn_scope:` junta todas as filhas na saída (futuros do escopo exigem `await` por nome; `return` dentro do escopo rejeitado). `cancel(id|future)` marca a tarefa para unwind no próximo safepoint de alocação, back-edge de loop `while`/`for` (inserido pelo lowering MIR) ou entrada de função gerada, e adicionalmente preempta workers paralelos via SIGURG (`pia_spin_forever` para testes de FFI) — o handler desenrola para o trampolim da tarefa exceto dentro de seções críticas do runtime (mutexes/malloc/GC, profundidade TLS), onde o safepoint seguinte é o backstop; `await` em cancelada falha em runtime e `block_on` é sucesso idempotente. Cancelar tarefa concluída é no-op. Açúcar `async def nome(params) -> ret:` desugara para um wrapper retornando `future[ret]` que spawna um thunk chamando o corpo privado `nome__async_body` (params com defaults vão ao wrapper e são repassados por nome; genéricos e recursão suportados; em métodos de impl é rejeitado com `E_ASYNC`). Canais: `channel[T]()`, `send` não-bloqueante, `recv -> option[T]` (`None` se vazio) e `recv_blocking -> option[T]` + `close(ch)` (espera em condvar no modo paralelo; no cooperativo drena tarefas pendentes e falha em deadlock sem produtores; `None` quando fechado e drenado; `send` em canal fechado falha em runtime), e `select:` sobre casos `v = recv(ch)`/`v = await(f)`/`default` (primeiro pronto em ordem; sem default bloqueia - condvar/poll no paralelo, drenagem no cooperativo com erro de deadlock; com default é não-bloqueante), inferindo cap+efeito `spawn`. Filas ilimitadas; tabela de canais com crescimento dinâmico sob lock (ids nunca reutilizados). Tabela de tarefas com resultados retidos por processo em diretório segmentado de crescimento dinâmico (segmentos de 64, até 262144 tarefas; segmentos nunca se movem, então leitores sem lock veem ponteiros estáveis publicados antes do contador). `raise` Pia não capturado dentro de uma task falha a task, não o processo: o trampolim da task instala um frame de exceção catch-all que registra a exceção no slot; `await`/`block_on`/`select` por await falham então em runtime com `task failed: <Exceção>`, enquanto `spawn_scope` junta filhas sem falhar. Falhas de runtime (`pia_fail`: bounds, overflow, `panic`) não são `raise` Pia e seguem fatais ao processo. Não há runtime de handlers de efeito nem preempção.

### Profile estrito (strict mode)

Strict é efetivo com `--strict`, com `--release` (release implica strict) ou com `[policy] strict = true` no `pia.toml` descoberto a partir da fonte (ADR 0005). Em strict:

- **Declaração obrigatória na fronteira exposta:** função exposta com caps/efeitos/privilégios inferidos não-vazios precisa declarar envelope (`#[cap]`/`#[effect]`/`#[privileges]` na função ou no módulo; teto de privilégios de ancestrais conta), senão `E_STRICT_UNDECLARED`. Função pura/sem autoridade não precisa declarar.
- **Caller-check incondicional** de caps/efeitos; para função interna sem declaração, o permitido é a própria inferência transitiva (o envelope do wrapper exposto é conferido contra a inferência completa).
- **Contratos exigem assinatura verificável:** `require_signed` — `.piai` sem assinatura, nulo, ou assinado sem trust roots configuradas é `E_TRUST_UNSIGNED_CONTRACT`.
- **Impls órfãos rejeitados** (`E_TRAIT_ORPHAN`, ADR 0006): o módulo do impl precisa definir o trait ou o tipo-alvo.
- `pia.lock` continua obrigatório quando há projeto (em qualquer modo); a chave do cache de build inclui `strict`.

### Trust

Verificado: clauses; `signed`, `hash`, `require signed`, `require signed by key`, `reject if unsigned`, `root`, `allow`; module→exposed; caller `require`; `require_trusted_imports`; trust não pode ser inventado; `hash` sha256 do fonte no contrato. **Verificação criptográfica de `.piai`:** `pia contract --sign-key <keyfile>` grava `provenance_signature` Ed25519 (`algorithm`/`key_id`/`signature`) sobre os bytes renderizados do contrato com o campo `null` (`pia keygen <keyfile>` gera a seed em arquivo 0600 e imprime a linha de root `<key_id> <pubkey_hex>`); ao consumir `.piai`, o loader verifica — quando trust roots estão configuradas (`--trust-root <file>` repetível ou `PIA_TRUST_ROOTS`) — assinatura válida por chave rooted não revogada, rejeitando unsigned (`E_TRUST_UNSIGNED_CONTRACT`), chave fora das roots (`E_TRUST_UNTRUSTED_KEY`) e assinatura inválida (`E_TRUST_SIGNATURE`); revogação por chave/hash (`--trust-revoke <file>`/`PIA_TRUST_REVOCATIONS`, formato `key <key_id>`/`hash <sha256>`) aplica mesmo sem roots (`E_TRUST_REVOKED`). Sem roots configuradas, a assinatura é ignorada (compatibilidade com contratos unsigned) — exceto em strict mode, onde `require_signed` rejeita contrato sem assinatura verificável contra roots configuradas. **Não** verifica rotação de chaves além das listas de revogação, origem remota, nem `require hash` de pacote externo.

### IFC tipado

Rótulos de fluxo de informação são tipos do checker: `Secret[T]`, `Untrusted[T]`, `TenantScoped[T]`, `Trusted[T]` (apagados no runtime; construção via wrappers de `std_security` — primitivas `__secret_wrap`/`__untrusted_wrap`/`__tenant_wrap`/`__trusted_wrap` gated — e fontes como `std_env.get_secret`, `std_fs.read_file_secret`, `std_io.read_line_untrusted`). Propagação explícita: operadores binários/unários juntam rótulos (prioridade de join com rótulo único: `Secret > TenantScoped > Untrusted > plain > Trusted`), `len`/`to_str`/`to_int`/`to_float` preservam o rótulo do operando, indexação e campos propagam rótulos do container e do elemento/campo, bindings de `match` sobre valor rotulado recebem o rótulo do scrutinee, condições de `if`/`match`/condicional rotulam o resultado (fluxo implícito por condição), f-strings juntam os rótulos das partes. Sinks: `std_io.print` rejeita `Secret`/`TenantScoped` em qualquer posição do tipo do argumento (`E_SECRET_PUBLIC`, além do mecanismo por atributo `#[data(secret)]` que permanece); `std_io.secure_log` aceita `Secret[str]` (desembrulha só para o sink); parâmetros plain (`str`, `int`, …) rejeitam valores rotulados por mismatch de tipo — `std_fs.write_file`, `std_net.tcp_send`/HTTP e `panic` incluso. Desem-onbrulho só explícito: `declassify(value, reason, authority)` remove todos os rótulos IFC (não converte tipos sink). Valores rotulados não podem instanciar parâmetros de funções genéricas (`E_IFC`; exceção: `std_io.print` após o check de sink, que aceita `Untrusted`/`Trusted`). `serialize`/`deserialize` rejeitam tipos rotulados e sink (`E_SERIALIZE`); `derive(show)` rejeita campos `Secret`/`TenantScoped` (`E_DERIVE_SECRET`). Limitações: fluxos explícitos + condições rotuladas (sem tracking completo de dependência de controle por atribuições em branches), joins são uniões de conjuntos (`Secret`+`TenantScoped` → `Secret[TenantScoped[T]]`, sem perder rótulos), `TenantScoped` é um rótulo único; `TenantId` opaco (cunhado só por `std_security.tenant_id` via primitivas gated `__tenant_id`/`__tenant_id_text`, apagado para `str`) dá identidade de tenant a parâmetros e a `tenant_scoped_for(tenant, valor)`, com pareamento verificado por `tenant_same` — separação por tenant em tempo de compilação (tipos indexados por tenant, ex. `Secret[TenantId]`) segue futura e exige redesenho dos rótulos como conjuntos. Tipos sink opacos com construtores gated por módulo e sinks mínimos: `SafeHtml` (`std_html.escape_html`, concat entre `SafeHtml`, sink `std_io.print_html`), `TrustedSqlString` (`std_sql.prepare` parametrizado com `SqlQuery{sql, params}` + executor SQLite via dlopen `execute`/`query`, e params tipados `SqlParam` com binding real em `prepare_typed`/`execute_typed`/`query_typed`), `ShellCommand` (`std_process.command` por argv + `run` via fork/execvp, cap/efeito `process`), `UrlTrusted` (`std_net.trust_url`/`trust_url_text` com allowlist exata/wildcard e bloqueio de hosts locais/privados/link-local, sink `http_get_trusted`), `FilePathSafe` (`std_path.confine` com confinamento lexical + resolução de symlinks em runtime ao root, sinks `std_fs.read_file_safe`/`write_file_safe`). Sem `Key`, `AuthorizationProof` como tipos. `no_public_secret`/`no_tenant_leak`/`explicit_declassify` seguem como policies sobre os atributos `#[data(...)]`.

## Contrato `.piai`

JSON schema `0.1`, output ordenado. Módulo: name/version/origin/package/hash/provenance_signature/trust_root/allowlist/policy, caps/effects/`module_privileges` (`null` quando não declarado)/trust, exposed_items, dependencies, confirm. Função: type_signature, params, `has_default` + `default` (árvore JSON da expressão default sobre o subconjunto reconstruível — literais, variáveis, construtores, chamadas, operadores, field/index, condicional, f-strings; fora dele, `null` e o loader sintetiza default primitivo), required/caller caps, module cap ceiling, effects, `privileges`/`caller_required_privileges`/`module_privilege_ceiling`, trust, data, origin/hash. Record fields/constructor (fields e params também carregam `default`). Enum constructor + named payload. Exceções expostas como item `exception` (type params, payload nomeado). Traits expostos carregam `associated_types` e `implementations` como objetos `{target, trait_type_args, associated_types, methods}` (agrupados por target+args). Somente expostos; sem `_nome`, corpo interno ou private constructors não listados. Tipos auxiliares verificados. Caps/effects emitidos são *inferidos reais* quando não explicitamente restringidos. Dependências externas verificadas (hash/signature) não.

**Contrato consumível (compilação separada):** quando um import não encontra o `.pia` da dependência, o loader procura o `.piai` irmão (mesmo basename, no diretório do importador ou nas raízes stdlib) e reconstrói uma `Ast.module_` sintética a partir do JSON (`compiler/contract_load.ml`): funções (assinaturas, type params/constraints, caps/efeitos/privilégios/data explícitos via atributos sintéticos, defaults reconstruídos), records, enums, opaque, exceções, traits com impls (métodos sintéticos com assinaturas especializadas por substituição de `Self`/type args/associados, corpos vazios definidos no `.o`) e valores com default sintetizável. O importador typecheca só contra o contrato (erros de tipo/caps/efeitos atravessam a fronteira). Para construir: `pia build dep.pia --object` produz `dep.o` (sem `main`), e `pia build main.pia` linka os objetos dos módulos-contrato (`<mod>.o` irmão do `.piai`); objeto ausente é `E_BUILD` explicando o comando. A geração pula corpos/globais/inits/construtores de módulos-contrato (definidos no `.o`) e emite a infraestrutura compartilhada (dispatch de traits, wrappers fnptr, corpos da stdlib, inits, construtores) como símbolos fracos (`PIA_WEAK` no header do runtime) para link multi-TU sem duplicatas. Limitações restantes: apenas contratos schema 0.3 são aceitos (schemas 0.1/0.2 removidos); padrões de default fora do subconjunto JSON caem para o default sintetizado primitivo. Instanciações novas de funções genéricas não-restritas de módulos-contrato linkam via thunks fracos emitidos no importador delegando à função original com type erasure definida no `.o` (genéricos restritos usam dicionários, não clones). Construtores de módulos-contrato são declarados (protótipo) no importador e definidos no `.o` linkado. **Lockfile (fase local):** com `pia.toml` descoberto subindo a partir da fonte, deps `path` resolvem sob suas raízes declaradas e o grafo é resolvido **transitivamente** (cada dep `path` com seu próprio `pia.toml` é seguida; dois roots distintos para o mesmo nome, dep registry em qualquer nível, ou ciclo além de 32 níveis são erro de lock). `pia.lock` (JSON: nome, versão exata, `source.kind=path` + path relativo ao projeto raiz, `checksum` sha256 da árvore `.pia`/`.piai` e `contract_sha256` sha256 dos `.piai` na árvore) é verificado — versão, path, checksum de árvore e checksum de contrato — antes de coletar dependências (`E_LOCK`); imports de módulos transitivos resolvem pelas raízes transitivas resolvidas. Grants `[permissions.<nome>]` por verbo são validados contra as caps inferidas das dependências diretas **e transitivas** (`E_LOCK_CAP_NOT_GRANTED`) e contra os privilégios requeridos (declarados ou inferidos) (`E_PRIVILEGE_NOT_GRANTED`); escopos string preenchem parâmetros `names`/`hosts`/`commands`/`paths` declarados pela dependência. os subcomandos `pia pion *` foram removidos do binário em 0.0.1 (pacote é ferramenta externa futura — ver `docs/PACKAGES.md`): o loader consome o manifesto/lock e as fontes já materializadas sob `.pion/vendor/<nome>/`, verificando checksums a cada `check`/`build`/`run`. Deps `git` (`{ git = url, rev = sha|branch|tag }` (adição/clone feitos pela ferramenta externa de pacotes)) clonam via CLI `git` para o cache por rev (`PIA_PION_CACHE` ou `~/.cache/pion/<nome>/<rev>`), pinam o sha resolvido no lock (`source.kind=git` + url + rev) e participam da mesma verificação de checksums/resolução transitiva; `update` externo repina branches via fetch + fast-forward. Registry por diretório local ou HTTP estático (`{ version = req, registry = dir|https://... }`, solver mínimo exato/wildcard/caret/tilde/comparadores com interseção de requisitos), workspace (`[workspace] members` com lock agregado na raiz), assinatura Ed25519 do lock (produzida pela ferramenta externa, verificada com `PIA_PION_TRUSTED_KEY`) e vendor como fonte preferencial (checksums batendo → `.pion/vendor`; a ferramenta externa copia também `pia.toml`) implementados. Registry via HTTP, solver com backtracking, cache endereçado por conteúdo de pacote e escopos de path com resolução em runtime (além de `FilePathSafe`) são fases futuras (`docs/PACKAGES.md`).

## Backend C99

C99 runtime tagged `PValue`; unit/bool/int/float/str/bytes/list/tuple/record/enum/exception. Construtores. C99 safe. Checked `malloc/realloc`; no exposed raw pointers; no `null`; checked integer arithmetic + overflow; numeric conversions checked; bounds; length-preserved strings incl NUL; no string truncation; safe construction; runtime tag checks; constructor verified compile-time. Module-level value ordering. `main`, `main(argv: list[str])`, `main -> int` e `main(argv) -> int` (`int` vira exit code do processo; outro retorno é `E_TYPE_RETURN` em codegen), process args. `pia run <file.pia> -- <args>...` encaminha os argumentos após `--` verbatim ao programa (sem shell) e o exit code do programa vira o exit code de `pia run` (128+sinal quando morto por sinal). 

**Source maps:** `pia build` also writes `<name>.exe.c.map.json` beside the generated C: `{version:1, entries:[{generated_line, file, line, column, end_line, end_column}]}` sorted by generated line. Entries are recorded at MIR statement emission (let/assign/field/index assign, return, if/while/for/with spans carried by MIR statements) with exact generated lines across the main, auxiliary and closure-segment buffers; statements eliminated by optimization and span-less synthetic statements (SSA joins/copies, plain expression statements) have no entry.

**Incremental build cache:** `pia build`/`pia run` (including `--object`) cache the generated C, source map and linked artifact under a content-addressed key: SHA-256 over the compiler version, the build-relevant options (release/unseal/visibility/trust roots), the `CC` selection, the C runtime sources, any extra linked contract objects, and per checked module its name, path and source hash. A hit restores the three outputs without re-running code generation or `cc`; any module or runtime change misses and recompiles. Entries live in `--cache-dir <dir>` / `$PIA_CACHE_DIR` / `$XDG_CACHE_HOME/pia` / `~/.cache/pia` (falling back to `<source directory>/.pia/cache`), are written atomically (temporary directory + rename, manifest last) and are only trusted after the stored artifact and generated C re-hash to the manifest values; failed builds are never cached and cache IO failures fall back to a real compile. Disable with `--no-cache` or `PIA_NO_CACHE=1`; inspect/remove with `pia cache info|clear [--cache-dir <dir>]` (`pia clean` does not clear the cache). Because code generation is whole-program, the reusable unit is the whole artifact keyed by the per-module hashes, not a per-module object. The checker still runs on every build, so a hit skips C generation + C compilation, not type checking. Set `PIA_CACHE_DEBUG=1` to log hits/stores to stderr.

**Reprodutibilidade:** o passo `cc` usa `-Wdate-time`, `-ffile-prefix-map=<cwd>=.` e `-ffile-prefix-map=<runtime-dir>=pia-runtime` e `-frandom-seed=<basename do output>`, para que fontes idênticas em diretórios diferentes produzam C gerado e executável idênticos. `scripts/verify.sh` pina isso buildando `hello.pia` duas vezes (`--no-cache`) em diretórios distintos e comparando `.exe.c` e `.exe` byte a byte. O compilador C (`CC`) e as fontes do runtime seguem parte da TCB: reprodutibilidade é sobre os insumos, não uma atestação do binário final.

**Memory:** conservative mark-sweep GC over every allocation (ADR 0002; allocator/GC subsystem in `runtime/pia_runtime_gc.c`, trait dictionaries in `runtime/pia_runtime_dict.c`, values/clone/arithmetic in `runtime/pia_runtime_values.c`, strings/rendering/conversions in `runtime/pia_runtime_strings.c`, core entry points in `runtime/pia_runtime.c`): blocks registered at `pia_xmalloc` with headers; collection triggered after 4 MiB allocated since the last cycle marks from registered module-global roots (`pia_gc_register_root` emitted in generated `main`), the exception-frame chain and a conservative C-stack scan, then traces marked blocks scanning contents as potential pointers (interior pointers resolve by range; cycles safe). False positives only retain garbage. Unreachable Pia allocations are reclaimed during execution; long processes no longer accumulate garbage without bound. An `atexit` handler frees every remaining block at exit, so ASan leak checking passes (`detect_leaks=1` in CI). `finally`/`errdefer` still do not reclaim file/OS resources (no implicit resource cleanup). `malloc` checked. Caught `raise` uses C `setjmp`/`longjmp` + explicit `pia_exn_top` restoration; uncaught `raise` on the main thread aborts (inside a spawned task it fails the task — see Efeitos). No runtime-check unwinding, `panic` unwinding, or C++ stack unwinding. Concurrency is real threads by default (see Efeitos above: GC under mutex with safepoints/write barriers, `PIA_COOPERATIVE=1` for the cooperative FIFO mode on the main thread). No formal proof, valgrind/fuzzing certification; tests build C + run + ASan/UBSan smoke.

## Diagnósticos

`Diagnostic` severity/code/span/message/notes/hints. Stable `E_LEX_*`, `E_PARSE_*`, `E_EXPOSE_*`, `E_IMPORT_*`, `E_TYPE_*`, `E_MATCH_*`, `E_MUTABILITY`, `E_CAP_*`, `E_EFFECT_*`, `E_PRIVILEGE_*` (`UNKNOWN`/`PARAM`/`VALUE`/`DUPLICATE`/`MISSING`/`MISSING_CALLER`/`OUTSIDE_MODULE`/`LIMIT`/`CONFLICT`/`NOT_GRANTED`), `E_PURE_VIOLATION`, `E_TRUST_*`, `E_SECRET_PUBLIC`, `E_DECLASSIFY`, `E_BUILD`, `E_IO`, `E_USAGE`, `E_RUN`, `E_TEST`. Lexer/parser expression spans; typechecker item spans; expected/got; exposure; caps/effects; trust; notes/hints. Rendered source snippets com linha + caret quando span aponta arquivo legível; no color rendering, automatic rename. Multi-error recovery em granularidade de função/módulo/dependência: erros independentes de tipos são coletados e reportados juntos numa única execução (parse de dependências idem); dentro de uma única função o primeiro erro ainda interrompe aquela função. Warnings (`severity=warning`) existem: `E_MATCH_REDUNDANT_CASE` para case inalcançável provado pelo mesmo algoritmo de utilidade contra a matriz dos cases não-guardados anteriores — inclui cobertura por união (nunca avisa em case alcançável; cases guardados anteriores nunca entram na matriz). Spans de `case` apontam para a keyword `case`.

### `pia check --json`

Success output is the warnings array (`[]` when there are none; warnings-only still exits 0); failure output array `Diagnostic.render_json` (warnings collected before the error are prepended). Fields `severity`, `code`, `span`, `message`, `notes`, `hints`. `span=null` or `{file,start_pos,end_pos}`; positions `{offset,line,column}`. `severity=error|warning`. JSON escaping incl quotes/backslash/control; ordered output + stable field order; checker `E_TYPE_*`, lexer + parser, `E_IO`, `E_USAGE`. `E_TEST` from `pia test`. No output mixed with plain rendering.

### `pia fmt`

`pia fmt <file.pia>` prints formatted source; `pia fmt --write <file.pia>` (`-w`) rewrites in place; `pia fmt --check <file.pia>` exits nonzero + `E_FORMAT` when formatting differs. Formatter: strips trailing spaces, trims leading + trailing blank lines, collapses consecutive blank lines, converts leading tabs to spaces, ensures one final newline, normalizes CRLF, and re-indents blocks canonically (4 spaces per lexer Indent level, +1 level inside brackets) using lexer token depths per line. Comments and line contents are preserved verbatim apart from leading indentation; interior spacing and syntax are not rewritten (not a full pretty printer). If the lexer rejects the indentation, falls back to whitespace-only normalization. Idempotent.

### `pia doc`

`pia doc <file.pia>` checks source + prints Markdown: title, one section per exposed item (`## name`, signature in a fenced block, and the `--` comment block directly above the item in source when present), then the deterministic checked `.piai` contract JSON fenced block under `## Contract`. Exposure + checking rules match `pia contract`. Comments are associated textually (comment block immediately above the item, attributes transparent); there is no HTML rendering.

### `pia new`

`pia new <directory>` creates a new directory + `main.pia` with checked `main` printing `hello, pia`. Existing destinations are rejected; no packaging registry + no generated scaffolds beyond `main.pia`. 

### `pia clean`

`pia clean [directory]`, directory default `.`, recursively removes generated `.exe`, `.exe.c`, `.build.log`, `.test.log`, `.piai`, `.test`, preserves `.pia` source + unrelated files; skips `_build` + dot directories. 

### `pia explain`

`pia explain <diagnostic-code>` prints concise registered explanation. Case-insensitive code. Unknown codes `E_USAGE`. `pia check --json` remains authoritative for emitted diagnostics; no autofix.

### `pia repl`

`pia repl`. Persistent checked REPL: imports, `let`/`let mut` bindings, sequential assignments, and declarations (`def`/`record`/`enum`/etc. blocks read until a blank line, secondary prompt `.. `) accumulate into the session declarations; later lines see earlier ones because every evaluation rebuilds one program from the accumulated prefix. Multiline entries continue (secondary prompt `.. `) while brackets are unbalanced, a string is open, the last line ends with an operator/comma, or an indented block (`...:`) is open; a blank line submits a block entry but is kept inside brackets/strings. Outside brackets a trailing-operator continuation is joined onto its logical line because Pia statements are line-oriented there. Statement blocks (`if`/`while`/`for`/`match`/`try`/`with`/...) execute in `main` as typed; other multiline expressions evaluate as `print(expression)`. `quit`/`exit`/EOF end the session; a rejected declaration leaves the session unchanged. Prompts `pia> `. No async input; generated temp artifacts cleaned.

### `pia watch`

`pia watch [file.pia] [check|build|run|test] [--once]`. File default `main.pia`, action default `check`. `--once` runs action once. Otherwise poll mtime every 0.5s + run on initial + changes. `check`, `build`, `run`, `test` share checked compilation (build/run go through the incremental cache above); `test` uses `pia test` on explicit `.pia`; no directory recursive watch.

### `pia lsp`

`pia lsp` runs a Language Server over stdio (Content-Length framing, hand-written JSON-RPC with zero dependencies): `initialize`/`shutdown`/`exit` lifecycle, incremental `textDocumentSync` (`openClose`, `change: 2`, `save.includeText`) over `textDocument/didOpen|didChange|didClose|didSave` — ranged edits are applied to the tracked document with UTF-16 position conversion, full-text changes remain accepted for compatibility, and stale document versions are ignored — plus `publishDiagnostics` driven by the checker (errors and warnings, severity `1`/`2`, checker code). Hover, completion, definition and signature help resolve through a symbol index built from the checker registry (cross-module signatures, exposure, record fields, enum constructors, trait-impl methods) with a syntactic fallback over the current file and its imported modules when the document does not check: completion offers locals, enclosing-submodule and ancestor symbols, imported names with checked signatures, members after `.` (submodules, imported types/submodules, record fields and trait methods of a syntactically typed variable), builtins and keywords, filtered by the typed prefix; hover shows the resolved signature, preceding `--` doc comment and origin module; definition jumps to the declaration span (including in imported files); signature help shows the active call's signature and active parameter. No codeactions.

## Comentário policy

Comments explain **why**, never **what**. Code readable. No obvious comments. Pia `--` (inline) e `*- ... *-` (multiline). Generated C no comments. We add comments only for invariants, external restrictions, project choices.
