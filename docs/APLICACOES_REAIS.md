# Pia — plano para aplicações reais (usabilidade)

> Auditoria de 2026-12-18 sobre o código (não só docs): `compiler/`,
> `runtime/`, `bin/`, `stdlib/`, `tests/`. Este documento é o plano
> executável derivado dela. O perfil verificado continua sendo
> `docs/PROFILE.md` + testes; quando este arquivo e o `PROFILE.md`
> divergirem, o comportamento implementado vence e este arquivo deve
> ser atualizado junto com a implementação (campo *Estado* por item).

## Veredito

A Pia já escreve programas pequenos/médios (CLI simples, scripts,
protótipos, servidor TCP/HTTP caseiro), mas ainda **não** é usável
para aplicações reais de longa duração, entrada não confiável,
volumes maiores e distribuição. Os bloqueadores são menos sintaxe
nova e mais: corretude do `fmt`, modelo de execução O(n²), tetos
duros do runtime, erros fatais não capturáveis, stdlib fina de I/O
e segurança opt-in por declaração.

## Já existe (não reconstruir)

Lexer/parser completos (records/enums/exceptions genéricos,
match exaustivo, closures, traits com supertraits/GATs/defaults/
specialization), checker com caps/effects/privilégios/trust/IFC,
`.piai` 0.3 consumível com `--object`, GC conservador
incremental/concorrente com write barriers, threads reais +
canais + `select`, crypto base (SHA-256/HMAC/PBKDF2/ChaCha20),
TCP + cliente HTTP/1.1, CLI completa (incl. LSP com
hover/completion/definition, REPL persistente, cache de build),
lockfile local fase 1, suíte de testes extensa.

## Fase 0 — parar de sangrar

- [ ] **`pia fmt` destrutivo**: o caminho AST-printer (arquivos sem
  comentários) trunca `match`/`try`, apaga corpo de closure e
  dedenta corpos de `if` (`compiler/pia_format.ml`). Corrigir para
  sempre usar o reindent por tokens (ou completar o printer) e
  adicionar teste round-trip sobre todos os exemplos.
- [ ] **GC workers >256**: o registro fixo faz threads acima do
  teto rodarem sem stack escaneada (objeto vivo coletável).
  Tornar o registro dinâmico ou recusar o spawn antes.
- [ ] **Tasks/canais**: tabelas fixas (1024 tasks / 256 canais)
  nunca reutilizadas matam programas longos. Crescimento dinâmico
  ou reuso de slots com semântica de `await` preservada.
- [ ] **`pia run` encaminha argumentos** (`pia run prog.pia -- a b`)
  e **`main -> int`** vira exit code (hoje `main` só pode retornar
  `unit` e `run` executa o binário sem argv).
- [ ] **`try_parse_int`/`try_parse_float -> option`** na stdlib:
  `to_int`/`to_float` atuais abortam o processo com entrada
  inválida (inutilizável para input de usuário).
- [ ] **Baseline verde**: `./scripts/verify.sh` + `dune test`
  antes/depois de cada mudança; goldens só mudam com justificativa.

## Fase 1 — fundação para aplicações

- [ ] **Erros capturáveis**: falhas de runtime (`to_int`, bounds,
  div0, overflow, chave ausente) viram `result`/`option` nas APIs
  de entrada do usuário ou exceção Pia capturável; `raise` não
  capturado em thread spawnada falha a task, não o processo;
  backtrace mínimo (função nos frames).
- [ ] **`std_fs` completo**: `exists`, `is_dir`, `list_dir`,
  `mkdir`, `remove`, `rename`, `stat`, `append`, leitura binária
  (`bytes`) e streaming por chunks — primitivas gated no mesmo
  modelo `__*` atual, com caps/efeitos inferidos.
- [ ] **`std_time`**: relógio monotônico (ms), `sleep_ms`,
  conversão unix→data (UTC) e formatação.
- [ ] **`std_process` com captura**: `run_capture` devolvendo
  stdout (e status), cwd/env opcionais.
- [ ] **`std_cli`**: parse de `argv` (flags `--k=v`, `-k v`,
  posicionais, `--help`) sobre `list[str]`, sem mudar o core.
- [ ] **`std_io`**: `eprint` (stderr) e `read_all` de stdin.
- [ ] **Refs honestas**: `*r = v` escreve no original (células) ou
  é rejeitado; exclusividade entre `&mut` vivos verificada;
  ref para campo/elemento se o modelo permitir.
- [ ] **Linguagem do dia a dia**: `break`/`continue`, `+=`/`-=`
  (e pares), `?` de propagação para `result`/`option`, literais
  hex/binários, float `1e3`, operadores bitwise/shift, promoção
  int→float explícita onde segura.

## Fase 2 — performance e robustez do runtime

- [ ] **Coleções**: hash map/set no runtime (hoje scan linear
  O(n) e construção O(n²)); `array` com push/reserve; remover a
  duplicidade `std_map`/`std_set` (listas associativas) ou
  implementá-las sobre o hash.
- [ ] **Strings**: string-builder (ou ligar os helpers C já
  existentes `pia_trim/lower/...`, hoje sem call sites), f-string
  e concat lineares, interning de literais; `std_string`/`std_json`
  sem concat quadrático por caractere.
- [ ] **Execução**: locais em stack (célula heap só quando
  capturado), field-index em vez de `strcmp` por acesso,
  dicionários de trait cacheados, tail calls garantidas no MIR,
  stdlib iterativa (sem recursão O(n) de stack em
  `map/filter/sort/...`), mergesort/`sort_by`.
- [ ] **Concorrência**: thread pool limitado, canais com
  backpressure opcional, `select` por condvar (não polling de
  1ms), remover sequestro de sinais ou salvar/restaurar handlers;
  cancelamento passando por `finally`/`errdefer`.
- [ ] **Assurance**: TSan no CI, fuzzing com corpus
  (lexer/parser/checker → C válido), property tests
  (JSON/sort/maps/serialize round-trips), benchmarks de runtime
  com orçamento, cobertura.

## Fase 3 — rede, ecossistema, plataforma

- [ ] **TLS** no cliente HTTP e servidor HTTP reutilizável
  (roteamento sobre `std_net`), UDP, timeouts configuráveis,
  I/O não-bloqueante integrado a `select`.
- [ ] **Executor SQL** sobre `TrustedSqlString` (params tipados),
  começando por SQLite via primitivas gated.
- [ ] **Crypto para programas**: streaming SHA-256/AEAD, HKDF,
  Argon2id, Ed25519 sign/verify, X25519, zeroização de segredos.
- [ ] **Texto Unicode**: iteração por codepoint em `std_string`,
  validação UTF-8, case mapping além de ASCII, tipo `char` se o
  core for estendido por RFC.
- [ ] **`pion` fases 2+**: fontes git/registry pinadas, solver de
  versão, `add/remove/update`, assinatura de pacote, vendor como
  fonte preferencial; workspace multi-target no `pia.toml`.
- [ ] **Portabilidade/distribuição**: camada POSIX isolada,
  Windows/MSVC no CI, binário de release publicado, runtime
  pré-compilado (`libpia_runtime.a`) e objetos por módulo com
  versão de ABI; debugger (DAP) consumindo source maps.
- [ ] **Segurança por padrão**: avaliar `--strict` como perfil
  default (ADR 0005), grants de privilégio em runtime para
  valores dinâmicos, IFC multi-rótulo e `TenantId` tipado.

## Tooling (contínuo)

- [ ] LSP: `rename`, `references`, `formatting`, `codeAction`,
  `documentSymbol`.
- [ ] REPL: history/completion, execução incremental via cache,
  `:type`/`:help`.
- [ ] `pia test`: timeout, filtro por nome, paralelo, fixtures.
- [ ] `pia watch`: observar o grafo de imports, não só o entry file.
- [ ] Diagnósticos: spans em expressões (hoje só item/função),
  testes que assertam span/caret, recovery no parser.

## Livros de divergência doc × código (corrigir junto)

- `ARCHITECTURE_REVIEW.md` é histórico (sem GC/LSP/async) — marcar
  ou reescrever o §4/§7.
- `PROFILE.md`: `1e3` (corrigido pelo lexer na Fase 1), fallback
  `rand` do `__random_int` (runtime é fail-closed), caminho
  `test/test_pia.ml`, contradição `fn[T]`.
- `ROADMAP.md` §Tooling ("resta LSP incremental/cache") — feito.
- `README.md`: caminhos `compiler/check_driver.ml`/`c_runtime.ml`
  inexistentes; CLI sem `pion`/`keygen`.
