# ADR 0007 — Biblioteca padrão: estabilidade, erros e encapsulamento

Status: aceito e implementado (incluindo o item 4, handles opacos,
com a re-tipagem das primitivas gated no checker, e os erros
tipados do item 2).

## Contexto

A stdlib são 21 módulos de fonte Pia comum (`docs/CORE.md`), mas até
agora sem política pública de estabilidade: nada dizia o que pode
mudar sem aviso, como erros devem ser reportados, nem quais campos de
tipos `record` expostos (`Socket.fd`, `Sha256Ctx.handle`, ...) são
detalhe de implementação. O resultado era drift silencioso: um módulo
(`std_cli`) existia no repo mas não no `dune install`; descrições em
`README`/`CORE.md` divergiam do código; contratos `.piai` da stdlib
não eram comitados nem conferidos.

## Decisão

### 1. Tiers de estabilidade

- **Estáveis** (mudança de API só em major, com migração): `std_string`,
  `std_list`, `std_option`, `std_result`, `std_math`, `std_path`,
  `std_set`, `std_map`, `std_time`, `std_cli`.
- **Estáveis com efeito**: `std_io`, `std_fs`, `std_env`, `std_rng`,
  `std_json` — mesmas regras, mais a revisão de caps/efeitos abaixo.
- **Sensíveis** (revisão de segurança obrigatória por mudança):
  `std_crypto`, `std_net`, `std_sql`, `std_process`, `std_security`,
  `std_html`.

A lista em `#[expose]` é o contrato: remover/renomear nome exposto,
mudar assinatura ou mudar semântica observável é breaking. Adicionar
nome novo é minor. A janela 0.x é o momento de concentrar breakings
pendentes (ver item 4).

### 2. Modelo de erros

- Falha **esperada** de E/S, parse ou recurso: `result[T, str]` com a
  mensagem do SO (`strerror`) ou texto estável do módulo. Nunca aborta.
- `option[T]` para ausência (`get_env`, `read_line`, `try_parse_*`).
- `panic` apenas para pré-condição do programador documentada na
  função (ex.: separador vazio em `split`/`replace`, preenchimento de
  `pad_*` com tamanho ≠ 1, expoente/fatorial negativo). Entrada não
  confiável nunca deve chegar a um `panic` — é o chamador que valida.
- Implementado: erros tipados por módulo substituindo o `str` em
  toda a superfície pública — `FsError` (`std_fs`), `JsonError`
  (`std_json`), `CryptoError` (`std_crypto`), `NetError`
  (`std_net`), `ProcessError` (`std_process`), `PathError`
  (`std_path`), `SqlError` (`std_sql`), `UnicodeError`
  (`std_string`). Cada módulo expõe `<módulo>_error_text` com a
  mensagem canônica (para `Other(str)`, a mensagem original do
  runtime, preservada verbatim). Internamente as primitivas seguem
  retornando `result[T, str]`; o classificador na fronteira do
  módulo mapeia as mensagens estáveis do runtime para variantes.
  Breaking para quem comparava/concatenava o erro como `str`.

### 3. Template de cabeçalho de módulo

Todo módulo com autoridade declara, nesta ordem: `#[expose(...)]`,
teto `#[privileges(...)]`, `#[cap(...)]`, `#[effect(...)]` — como
`std_crypto`/`std_net` já faziam. Módulos puros declaram só o que
inferem (ex.: `#[effect(fail)]` onde há `panic` alcançável); a
inferência transitiva continua sendo a autoridade, o cabeçalho é o
teto declarado conferido pelo checker. `scripts/check_stdlib.sh`
confere formato, `check --strict` e drift de contrato de todos os
módulos no `verify.sh`.

Exceção registrada: `std_sql` usa o domínio de privilégio `db.*`;
não existe efeito/cap `db` no vocabulário de `#[effect]`/`#[cap]`
(ver `security_checks.ml`), então o módulo fica só com
`#[privileges(db.execute)]` até o compilador aceitar o domínio.

### 4. Handles opacos (implementado)

`Socket`, `TlsSocket`, `TlsListener`, `Sha256Ctx` e `AeadStream`
eram `record` com um campo `int` exposto: qualquer importador podia
forjar `Socket(fd = 0)`. A correção re-tipou as primitivas gated no
checker (`check_synthetic.ml` + arms explícitos em
`check_calls.ml`): `__tcp_connect`/`__tcp_listen`/`__tcp_accept`
retornam `result[std_net::Socket, str]`, envio/recebimento recebem
`Socket` em vez de `int`, e o equivalente em `std_crypto` para
`Sha256Ctx`/`AeadStream` — o mesmo desenho de
`__builder_new -> StringBuilder`. A representação de runtime é o
mesmo `int` boxed; só os tipos do checker mudaram. Os cinco tipos
são `opaque` hoje: construção fora do módulo dono é
`E_CONSTRUCTOR_UNEXPOSED`. Dois detalhes: `__tls_close` servia
socket e listener, então ganhou a irmã `__tls_listener_close`
(mesmo C `pia_tls_close`, em `cgen_calls.ml`); e os helpers
internos de servidor HTTP em `std_net` viraram genéricos sobre
closures `recv`/`send`, já que não há mais um `fd` cru comum a
TCP e TLS. Breaking para quem construía/acessava `.fd`/`.handle`
— ninguém na árvore fazia isso fora dos próprios módulos (os dois
usos em testes passaram a comparar os handles diretamente).

### 5. Contratos comitados

`stdlib/contracts/<módulo>.piai` é a baseline pública de cada
módulo, regenerada com `scripts/check_stdlib.sh --update` (o campo
`origin` é normalizado para `stdlib/<arquivo>` porque o gerador
embute o path absoluto). Mudança de contrato sem atualização
consciente da baseline falha o gate — é o diff revisável de API.

### 6. Monólitos divididos em submódulos flat + fachada

`std_net`, `std_crypto`, `std_string` e `std_json` foram divididos
em arquivos `std_<lib>_<parte>.pia` (ex.: `std_net_socket.pia`,
`std_crypto_kdf.pia`, `std_string_builder.pia`,
`std_json_parse.pia`), com o arquivo original virando fachada que
re-exporta a superfície pública — imports existentes não mudam.
Submódulos de pasta (`std_net/socket.pia`) foram tentados primeiro,
mas o `dune install` achata subdiretórios na instalação (destinos
`são basenames`), o que quebraria a distribuição instalada; os
arquivos flat instalam corretamente. Consequências no checker:
nomes canônicos dos handles mudaram para o submódulo flat
(`std_net_socket::Socket`, `std_crypto_hash::Sha256Ctx`,
`std_string_builder::StringBuilder`), os gates de primitivas
gated aceitam o prefixo `<lib>_` além de `<lib>::` (com a mesma
proveniência por path), e os padrões de bounds em
`security_checks.ml` foram atualizados para os nomes qualificados
novos. Verificado com `dune install` real: binário instalado +
`share/pia` resolvem as fachadas e executam.

### 7. Spans de diagnóstico cross-module

Diagnósticos de mismatch entre módulos apontavam para linhas
internas da stdlib em vez do call site. Causas combinadas:
(1) spans de expressões chaveados por endereço físico em tabela
global — nós mortos de um módulo podiam colidir com nós de outro;
(2) `current_span` global nunca restaurado ao sair de uma
subexpressão, vazando o span da última expressão checada;
(3) statements `Expr`/`assert` sem span registrado. Correções:
registro deferido dos spans do parser só após promover a AST à
major heap (`Gc.major()` em `Parser.parse`, endereços estáveis),
limpeza da tabela no início de cada compilação no loader,
save/restore do `current_span` em `check_expression`, e registro
de span para statements de expressão/assert. Regressão coberta em
`test_backend_cli` ("cross-module mismatch span at call site").
