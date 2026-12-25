# Pia — Core mínimo e bibliotecas

> Fronteira normativa entre o núcleo da linguagem e as bibliotecas.
> Pia segue o modelo de C: **o core é mecanismo; comportamento de domínio é biblioteca.**
> O perfil efetivamente verificado continua em [`PROFILE.md`](PROFILE.md);
> distribuição de pacotes por terceiros é especificação futura em [`PACKAGES.md`](PACKAGES.md).

---

## 1. Princípio

O núcleo do Pia contém somente mecanismos que:

1. não podem ser expressos em fonte Pia sobre primitivas existentes; ou
2. precisam ser conhecidos pelo checker para preservar soundness (tipos,
   exposição, fluxos `secret`, caps/efeitos); ou
3. fazem parte da representação de runtime que o código gerado em C expõe.

Todo o resto — algoritmos de coleções, texto, matemática, paths, encodings,
formatos, políticas de rede/arquivos/banco — é **biblioteca em fonte Pia**,
sem alterar o compilador. É assim que `stdlib/` já funciona
(`std_list`, `std_string`, `std_math`, `std_option`, `std_result`), e é
assim que pacotes de terceiros entrarão depois do `pion` (ver `PACKAGES.md`).

Não há prelude implícito nem import automático: biblioteca se importa
explicitamente (`from std_string import trim`), como qualquer outro módulo.

---

## 2. O que é core

### Linguagem

- lexer, parser, AST e spans/diagnósticos;
- módulos fechados por padrão com `#[expose]` explícito, submódulos e imports;
- tipos: primitivos, `list`, tuplas, `option`, `result`, records, enums,
  aliases transparentes, tipos opacos, genéricos, traits e constraints checadas;
- funções, closures, recursão, defaults e named args;
- `match`/guards, exceções (`raise`/`try`), mutabilidade checada;
- sistema de atributos de segurança: caps, efeitos, trust, data, policy, confirm.

### Checker

- inferência/unificação, registro de módulos e exposição;
- inferência transitiva de caps/efeitos e checagem de `pure`;
- checagens de trust declaradas e fluxo mínimo `secret → std_io.print`;
- contrato público determinístico `.piai`.

### Backend C99

- codegen para C99 e runtime de valores etiquetados (`PValue`);
- aritmética/bounds/alocação checados; strings/bytes com comprimento preservado;
- construtores, records/enums, closures com células compartilhadas e exceções.

### Builtins primitivos retidos

Somente mecanismos de representação ou de segurança — nenhum algoritmo
de domínio:

| Builtin | Por que é core |
|---|---|
| `__print`, `__secure_log` | escrita crua no único sink de saída do processo; primitivas internas, só resolvidas dentro de `std_io` — a API pública `std_io.print`/`std_io.secure_log` é biblioteca, mas o checker conhece `std_io::print` como sumidouro público para enforcement de `secret` |
| `len` | tamanho intrínseco de `list`/`str`/`bytes`/tupla na representação |
| `clone` | cópia profunda da representação; semântica do checked kind `Clone` |
| `to_str`, `to_int`, `to_float` | conversão de representação; `to_str` participa do checked kind `Show` |
| `panic`, `assert` | aborto controlado do processo |
| `declassify` | escape hatch explícito do IFC mínimo; mecanismo, não política |
| `__print`/`__secure_log`/`__read_line` | internos de `std_io` (gate por módulo); `read_line` é a única fonte de stdin |
| `__read_file`/`__write_file` | internos de `std_fs`; primitivas mínimas de arquivo do runtime |
| `__get_env` | interno de `std_env` |
| `__now` | interno de `std_time` (segundos desde a época) |
| `__random_int` | interno de `std_rng` (`/dev/urandom` com fallback `rand`) |
| `__tcp_connect`/`__tcp_listen`/`__tcp_accept`/`__tcp_send`/`__tcp_recv`/`__tcp_close`/`__tcp_local_port` | internos de `std_net`; sockets TCP do runtime (descritor inteiro rastreado pelo runtime, timeouts de connect/IO limitados, falhas esperadas como `Err` tipado `NetError` na fronteira de `std_net`) |
| `__sha256`/`__hmac_sha256`/`__pbkdf2_sha256`/`__chacha20_poly1305_encrypt`/`__chacha20_poly1305_decrypt` | internos de `std_crypto`; primitivas criptográficas do runtime (SHA-256/HMAC/PBKDF2/ChaCha20-Poly1305; parâmetros inválidos e falha de autenticação como `Err`) |
| `__random_bytes` | interno de `std_crypto`; bytes aleatórios de `/dev/urandom` (falha fechada, cap/efeito `rng`) |
| `__secret_wrap`/`__untrusted_wrap`/`__tenant_wrap`/`__trusted_wrap` | internos de `std_security`; identidade no runtime (os rótulos vivem no checker) |
| `__html_escape` (`std_html`), `__sql_template` (`std_sql`), `__shell_command`/`__exec_argv` (`std_process`), `__trust_url`/`__url_trusted_text` (`std_net`), `__file_path_safe` (`std_path`), `__file_path_text` (`std_fs`) | internos dos módulos de sink; únicos construtores/extratores dos tipos sink opacos (`__exec_argv` via fork/execvp, cap/efeito `process`) |

As primitivas `__*` não são superfície do usuário: só o módulo
`std_*` dono pode chamá-las (gate no checker por nome de módulo);
fora dele são `E_TYPE_UNKNOWN`. O wrapper público correspondente
carrega caps/efeitos inferidos (`fs`, `env`, `time`, `rng`, `stdio`).

Critério operacional: se o checker ou o codegen precisa conhecer o nome
para preservar uma garantia, é core. Se é apenas um algoritmo sobre
valores que a linguagem já representa, é biblioteca.

---

## 3. O que é biblioteca

Bibliotecas são módulos Pia comunes, com `#[expose]` estreito, dependentes
apenas do core e de outras bibliotecas declaradas por import:

| Módulo | Domínio |
|---|---|
| `std_list` | algoritmos sobre `list[T]` |
| `std_string` | texto: `trim`, `lower`, `upper`, `starts_with`, `ends_with`, `replace`, `split`, `join`, `repeat`, padding, `slice`, `lines`, `words`… |
| `std_path` | paths lexicais: `join`, `basename`, `dirname`, `extension`, `normalize`, `is_within` |
| `std_math` | matemática inteira |
| `std_option` / `std_result` | combinadores de `option`/`result` |
| `std_io` | saída de processo: `print`/`secure_log` sobre as primitivas internas `__print`/`__secure_log` |
| `std_json` | JSON puro em Pia: enum `Json`, `parse`/`dumps`/`dumps_pretty` e acessores |
| `std_net` | rede: TCP cliente/servidor + cliente HTTP/1.1 sobre as primitivas internas `__tcp_*` (cap/efeito `net`) |
| `std_crypto` | criptografia: SHA-256/HMAC/PBKDF2, hash de senhas, AEAD ChaCha20-Poly1305 e aleatoriedade do SO sobre as primitivas internas `__sha256`/`__hmac_sha256`/`__pbkdf2_sha256`/`__chacha20_poly1305_*`/`__random_bytes` (cap/efeito `crypto`; `rng` em `random_bytes`), mais codecs hex/base64 em Pia puro |
| `std_security` | rótulos IFC tipados `Secret[T]`/`Untrusted[T]`/`TenantScoped[T]`/`Trusted[T]` sobre as primitivas `__secret_wrap`/`__untrusted_wrap`/`__tenant_wrap`/`__trusted_wrap` (propagação e sinks são do checker) |
| `std_html` | `SafeHtml` por escaping (`__html_escape`); sink `print_html` em `std_io` |
| `std_sql` | `TrustedSqlString` parametrizado (`SqlQuery{sql, params}` via `__sql_template`) + executor SQLite via dlopen (`execute`/`query`, params bindados como TEXT, e variantes tipadas `prepare_typed`/`execute_typed`/`query_typed`) |
| `std_time` | relógio: `now_unix`, `now_monotonic_ms`/`sleep_ms`, `DateTime`/`unix_to_utc`/`format_iso_utc` (cap/efeito `time`) |
| `std_env` | `get_env`/`get_secret` sobre `__get_env` (cap/efeito `env`) |
| `std_rng` | `random_int` inclusivo sobre `__random_int` (cap/efeito `rng`) |
| `std_set` / `std_map` | aliases sobre os tipos nativos `set[T]`/`map[K,V]` hash-indexados |
| `std_cli` | parsing de argv em Pia puro sobre `list[str]` (`flag_value`/`has_flag`/`positionals`/`help_requested`) |
| `std_process` | `ShellCommand` por argv (`__shell_command`) + execução (`__exec_argv`, fork/execvp; cap/efeito `process`) |

Regras para código novo:

1. **Comece como biblioteca.** Nova funcionalidade nasce em `stdlib/` (ou em
   pacote futuro) como fonte Pia. Nenhuma mudança de compilador é necessária
   para adicioná-la — esse é o teste da fronteira.
2. **Só promova a primitiva de core se passar no checklist da seção 4.**
3. **Primitiva de core é mecanismo mínimo.** Leitura/escrita de arquivos é
   exatamente isso: primitivas gated pequenas no runtime (`__read_file`/
   `__write_file` retornando `result`, nunca `panic` por falha esperada);
   a política (confinamento de paths, tipos opacos de domínio) mora nas
   bibliotecas `std_fs`/`std_path` escritas em Pia, nunca como casos
   especiais no checker.
4. **Nome de biblioteca nunca é caso especial no compilador.** O checker não
   conhece `std_string`, `std_path` etc.; resolução é só busca de módulos.
   Exceção registada: `std_io::print` é nomeado pelo checker apenas como
   sumidouro público de IFC (seção 4, item 2) — garantia de segurança, não
   algoritmo; e as primitivas `__print`/`__secure_log` só são resolvidas
   dentro do módulo `std_io`.
5. **Exposição estreita.** Biblioteca expõe wrappers intencionais; helpers
   internos ficam fora do `#[expose]`.

---

## 4. Checklist de promoção a builtin do core

Todas as respostas precisam ser "sim" para justificar código novo no core:

- [ ] Não é expressível em fonte Pia usando as primitivas atuais?
- [ ] O checker precisa conhecer a operação para manter uma garantia
      (tipos, exposição, caps/efeitos, IFC, trust)?
- [ ] A semântica depende da representação de runtime (layout, cópia,
      conversão, sink do processo)?
- [ ] A primitiva é menor e mais simples que qualquer implementação
      em linguagem — e o custo foi medido, não presumido?

Se qualquer resposta for "não", a implementação correta é uma biblioteca.

---

## 5. Migração registrada: algoritmos de string fora do core

`trim`, `lower`, `upper`, `starts_with`, `ends_with`, `replace`, `split` e
`join` eram builtins do compilador (checker + C embutido). Foram movidos
para `std_string` como fonte Pia pura, sobre as primitivas `len`,
indexação, concatenação e igualdade. A semântica foi preservada:

- case conversion e `trim` são ASCII (sem locale/normalização Unicode);
- `trim` remove espaço, `\t`, `\n`, `\r`, `\x0b`, `\x0c`;
- `replace`/`split` rejeitam separador vazio com `panic`;
- `replace` é left-to-right e não sobreposto;
- `split` preserva segmentos vazios, inclusive o final.

Uso passa a exigir import explícito:

```pia
from std_io import print
from std_string import trim, split, join

def main() -> unit:
    print(join(split(trim(" a,b "), " "), ","))
```

O açúcar de método sintático continua existindo no parser
(`valor.startswith(x)` → chamada a `starts_with`), mas a função resolvida
é a da biblioteca importada — sintaxe é mecanismo do core; algoritmo é
biblioteca. Funções importadas também funcionam como valores first-class,
como qualquer função top-level checada.

Trade-off aceito: implementações em fonte Pia são menos eficientes que C
dedicado. Correção e fronteira têm prioridade; otimização futura, se
necessária, entra como primitiva mínima medida (seção 4), não como
conjunto de builtins por algoritmo.

## 5b. Migração registada: saída (`print`) fora do core

`print`/`secure_log` eram builtins do compilador (resolvidos por nome no
checker, sem import — ao contrário de `stdio.h` em C, onde usar `printf`
sem `#include <stdio.h>` é erro). Foram movidos para `std_io` como fonte
Pia comum, sobre as primitivas internas `__print`/`__secure_log` (o
`write` por baixo do `stdio`): só o módulo `std_io` resolve essas
primitivas; fora dele, `__print` é nome desconhecido com hint de import.

Uso passa a exigir import explícito, como qualquer biblioteca:

```pia
from std_io import print

def main() -> unit:
    print("hello, pia")
```

Sem o import, `print` é nome desconhecido (breaking change registado no
`CHANGELOG.md`). As garantias foram preservadas na mudança: caps/efeitos
`stdio` são inferidos da primitiva chamada pelo corpo de `std_io.print`
(propagação transitiva comum), e o fluxo `secret → std_io.print` continua
rejeitado — agora no call site, porque dentro do wrapper genérico só se
vê o parâmetro de tipo (exceção à regra 4 da seção 3).

---

## 6. Verificação da fronteira

A fronteira é testável e deve continuar sendo:

- nenhum nome de biblioteca (`std_*`, `trim`, `split`…) aparece como caso
  especial no checker/codegen/runtime além da tabela de primitivas do §2;
- `stdlib/` cresce sem mudanças correspondentes em `compiler/`
  (ex.: `std_path` foi adicionada só com fonte Pia + entrada no install);
- `pia test stdlib/tests` cobre cada biblioteca distribuída;
- remover uma biblioteca nunca quebra o core — só quem a importa.
