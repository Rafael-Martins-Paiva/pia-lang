# Pia — Gramática inicial proposta

> Esqueleto EBNF para guiar lexer/parser.  
> Não é gramática completa nem implementação.  
> Sintaxe conceitual inspirada em Python com atributos `#[...]`.

---

## 1. Convenções

```text
UPPERCASE       terminais léxicos
lowercase       não terminais
{ x }           zero ou mais
[ x ]           opcional
x | y           alternativa
"literal"       token literal
NEWLINE         quebra de linha sensível
INDENT/DEDENT   indentação
```

A gramática inicial pode simplificar f-strings, patterns, decorators e layout; precisa ser fixada antes de implementar parser.

---

## 2. Lexical

```ebnf
ident        = ( letter | "_" ) { letter | digit | "_" } ;
type_ident   = letter { letter | digit | "_" } ;

int          = digit { digit | "_" } ;
float        = digit { digit } "." digit { digit } [ exponent ] ;
string       = '"' { string_char | escape } '"' ;
fstring      = "f" '"' { fstring_char | "{" expression "}" } '"' ;
bytes_lit    = "b" '"' { byte_char | escape } '"' ;

comment      = "--" { any - NEWLINE } NEWLINE
             | "*-" { any - "*-" } "*-" ;
attribute    = "#[" attribute_body "]" ;
keyword      = "def" | "record" | "enum" | "match" | "case"
             | "if" | "else" | "elif" | "while" | "for" | "return"
             | "from" | "import" | "as" | "with" | "raise"
             | "try" | "finally" | "exception" | "module" | "pure" | "unsafe"
             | "let" | "mut" | "type" | ... ;
```

Comentário `--` vai até o fim da linha; `*- ... *-` é multilinha (o mesmo delimitador abre e fecha; não fechado é `E_LEX_UNTERMINATED_COMMENT`). Atributos continuam `#[...]`. F-strings precisam regras de escaping e quais expressões são permitidas. `...` é type hole/documentação, não necessariamente runtime.

---

## 3. Módulo

```ebnf
module_file  = { module_attribute } { item } EOF ;
module_attribute
             = attribute NEWLINE ;

item         = function
             | record_decl
             | enum_decl
             | value_decl
             | exception_decl
             | import_decl
             | module_decl
             | type_decl
             | ... ;

module_decl  = { attribute } "module" ident ":" NEWLINE
               INDENT { item } DEDENT ;
```

Atributos reconhecidos no topo de módulo:

```ebnf
expose_attr   = "#[" "expose" "(" expose_list ")" "]" ;
expose_list   = expose_name { "," expose_name } | "all" | "*" ;
expose_name   = ident ;

cap_attr      = "#[" "cap" "(" cap_list ")" "]" ;
cap_list      = cap_name { "," cap_name } ;
cap_name      = ident ;

effect_attr   = "#[" "effect" "(" effect_list ")" "]" ;
effect_list   = effect_name { "," effect_name } | "pure" ;
effect_name   = ident ;

trust_attr    = "#[" "trust" "(" trust_body ")" "]" ;
trust_body    = trust_clause { "," trust_clause } ;
trust_clause  = "signed" string
              | "hash" string
              | "require" "signed" [ "by" string ]
              | "reject" "if" "unsigned"
              | "root" string
              | "allow" string
              | "require" ident { string } ... ;

policy_attr   = "#[" "policy" "(" policy_name { "," policy_name } ")" "]" ;
policy_name   = ident ;

confirm_attr  = "#[" "confirm" "(" confirm_name ")" "]" ;
confirm_name  = "dev_only" | "legacy" | "migration" ;

derive_attr   = "#[" "derive" "(" derive_name { "," derive_name } ")" "]" ;
derive_name   = ident ;
```

`pure` e `rng` são valores de `#[effect]`, não de `#[expose]`. `#[effect(pure, rng)]` é inválido: `pure` não combina com outros efeitos. `#[expose(all)]` exige `#[confirm(dev_only)]`, salvo migração explícita, e `no_expose_all` pode banir.

---

## 4. Atributos de função / item

```ebnf
function     = { attribute } "def" ident [ type_params ]
                 "(" [ params ] ")" [ "->" type ] [ where_clause ] ":"
                 block ;

where_clause = "where" where_constraint { "," where_constraint } ;
where_constraint = type_ident ":" type_ident [ type_args ] ;

trait_decl   = { attribute } "trait" type_ident [ trait_type_params ] ":" NEWLINE
                 INDENT trait_members DEDENT ;
trait_type_params = "[" type_ident { "," type_ident } "]" ;
trait_members = { trait_member } ;
trait_member = trait_associated_type | trait_method ;
trait_associated_type = "type" type_ident NEWLINE ;
trait_method = "def" ident "(" [ trait_params ] ")" [ "->" type ] NEWLINE ;
trait_params = trait_param { "," trait_param } [ "," ] ;
trait_param  = ident ":" type ;
trait_impl   = { attribute } "impl" type_ident [ type_args ] "for" type ":" NEWLINE
                 INDENT { trait_impl_member } DEDENT ;
trait_impl_member = function | impl_associated_type ;
impl_associated_type = "type" type_ident "=" type NEWLINE ;
type_args    = "[" type { "," type } "]" ;

param        = ident ":" type [ "=" expression ]
             | "*" ident ":" type
             | "**" ident ":" type ;
params       = param { "," param } [ "," ] ;

attribute    = expose_attr
             | cap_attr
             | effect_attr
             | trust_attr
             | confirm_attr
             | derive_attr
             | data_attr
             | ... ;

data_attr    = "#[" "data" "(" data_label { "," data_label } ")" "]" ;
data_label   = "secret" | "public" | "trusted" | "untrusted" | ident ;
```

Atributos `#[cap]`, `#[effect]`, `#[trust]`, `#[data]`, `#[confirm]`, `#[expose]` em função/item seguem verificação separada. `#[expose]` no topo lista nomes; não substitui anotação `pub` por item.

---

## 5. Tipos

```ebnf
type         = base_type
             | type_ident
             | type_ident "." type_ident
             | type_apply
             | list_type
             | array_type ?
             | option_type
             | result_type
             | record_type ?
             | type "->" type
             | type_projection
             | "(" type { "," type } ")" ;

base_type    = "unit" | "bool" | "int" | "float" | "str" | "bytes" ;

type_apply   = type_ident "[" type { "," type } "]" ;
type_params  = "[" type_param { "," type_param } "]" ;
type_param   = type_ident [ ":" type_ident ] ;
list_type    = "list" "[" type "]" ;
option_type  = "option" "[" type "]" ;
result_type  = "result" "[" type "," type "]" ;
type_projection = type_ident "::" type_ident ;

array_type   = "array" "[" type "]" ;    # só se semântica de memória for definida
```

Construções planejadas: `map`, `set`, `record`, `enum`, `opaque`, `secret`, `trusted`, `untrusted`, `tenant`. Evitar múltiplos nomes para `str/string`, `unit/None`, `list/array`, etc. antes da implementação.

---

## 6. Records / enums

```ebnf
record_decl  = { attribute } "record" type_ident [ type_params ]
                 [ "(" params ")" ] ":"
                 NEWLINE INDENT field_list DEDENT ;

field_list   = { field_decl } ;
field_decl   = ident ":" type [ "=" expression ] NEWLINE ;
```

Uma sintaxe compacta também pode aceitar `record Name(param: type, ...): ...`, como em exemplos conceituais. Campos só são externos se contrato disser.

```ebnf
enum_decl    = { attribute } "enum" type_ident [ type_params ] ":"
                 NEWLINE INDENT enum_case { enum_case } DEDENT ;

enum_case    = type_ident [ "(" enum_payload ")" ] NEWLINE ;
enum_payload = type { "," type }
             | ident ":" type { "," ident ":" type } ;
```

---

## 7. Blocos e statements

```ebnf
block        = NEWLINE INDENT { statement } DEDENT
             | simple_statement NEWLINE ;

statement    = simple_statement NEWLINE
             | if_stmt
             | match_stmt
             | with_stmt
             | while_stmt
             | for_stmt
             | try_stmt
             | ... ;

simple_statement
             = expression
             | assignment
             | value_decl
             | "return" [ expression ]
             | "raise" expression
             | ... ;

assignment   = [ "let" ] [ "mut" ] ident [ ":" type ] "=" expression
             | expression "=" expression ;

if_stmt      = "if" expression ":" block
               { "elif" expression ":" block }
               [ "else" ":" block ] ;

while_stmt   = "while" expression ":" block ;
for_stmt     = "for" ident "in" expression ":" block ;
```

Atribuição em Pia precisa escolher se variáveis são imutáveis por padrão, sintaxe `let`, escopo, shadowing e regra linear. `let mut` é exemplo, não regra final.

---

## 8. `match`

```ebnf
match_stmt   = "match" expression ":" NEWLINE
               INDENT { case_clause } DEDENT ;

case_clause  = "case" pattern [ "if" expression ] ":" block ;
```

Exemplo:

```python
match cfg.port:
    case 443:
        print("modo seguro")
    case 80:
        print("tráfego em claro")
    case _:
        print(f"porta custom: {cfg.port}")
```

```ebnf
pattern      = literal
             | ident
             | "_"
             | type_ident
             | type_ident "(" [ pattern { "," pattern } ] ")"
             | type_ident "." type_ident "(" [ pattern { "," pattern } ] ")"
             | ident ":" type ?
             | pattern "if" expression ? ;
```

Checks: nomes de constructor resolvidos, aridade, tipos, exhaustiveness, guards, shadowing, nested patterns, constructor exposure. `case Constructor(x, y) if x > 0`, `case Constructor(x):`, `case _:` são exemplos conceituais.

---

## 9. `with`

```ebnf
with_stmt    = "with" cap_binding { "," cap_binding } ":" block ;
cap_binding  = ident ":" type ;
```

Exemplo:

```python
with fs: Fs, net: Net, rng: Rng:
    ...
```

Checks:

```text
CapCaller(with_block) = CapCaller(outer) ∪ bindings
capability type matching
capability unforgeability
linearity / borrow / transfer
required caps of calls inside block ⊆ CapCaller(with_block)
```

---

## 10. `with` não substitui argumentos por si só

`with` fornece capacidades no escopo; funções ainda declaram `#[cap(...)]`. O checker verifica caller. Whether capability values are passed explicitly, implicitly, or by runtime context is an implementation detail, but must preserve no ambient authority.

---

## 11. Imports

```ebnf
import_decl  = "from" module_path "import" import_item
               { "," import_item } ;
import_item  = ident [ "as" ident ] ;
module_path  = ident { "." ident } ;
```

Checks:

```text
module exists
name ∈ Exposed(module)
exposed type/cap/effect/trust/data contract available
trust policy satisfied
no unexposed import
no dynamic import unless explicitly unsafe + capability + policy
alias does not change exposure checks
```

---

## 12. Expressões

```ebnf
expression   = literal
             | ident
             | expression "." ident
             | expression "(" [ argument { "," argument } ] ")"
             | expression "[" expression "]"
             | expression "." ident "(" [ argument { "," argument } ] ")"
             | unary_op expression
             | expression binary_op expression
             | expression "if" expression "else" expression
             | list_expr
             | record_expr
             | match_expr ?
             | ... ;

argument     = expression | ident "=" expression ;

list_expr    = "[" [ expression { "," expression } ] "]" ;
list_comp    = "[" expression "for" ident "in" expression [ "if" expression ] "]" ;
record_expr  = type_ident "(" [ field_arg { "," field_arg } ] ")" ;
field_arg    = ident "=" expression | expression ;

binary_op    = "+" | "-" | "*" | "/" | "%" | "==" | "!=" | "<" | "<=" | ">" | ">="
             | "and" | "or" | "is" | "in" | ... ;
unary_op     = "-" | "not" | ... ;
```

F-strings: sintaxe `f"..."`; regras precisam fixar escape, output classification, `secret`, escaping contextual (`SafeHtml`, SQL, shell, URL), formatação, debug `!r`, conversions `!s`, `!a`, width, precision, nested expressions.

---

## 13. Contrato `.piai`

Gramática separada. `.piai` é generated interface; pode ser renderizado texto ou JSON. Schema proposto em `CONTRACT.md`. Não incluir corpo interno. Não incluir `_nome`. Não incluir construtores/campos privados. Incluir versão, hash, trust, caps, effects, data, policy, origem, dependências.
