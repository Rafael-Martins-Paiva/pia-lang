# Pia — plano para aplicações reais (usabilidade)

> Auditoria de 2026-12-18 sobre o código (não só docs): `compiler/`,
> `runtime/`, `bin/`, `stdlib/`, `tests/`. Este documento é o plano
> executável derivado dela. O perfil verificado continua sendo
> `docs/PROFILE.md` + testes; quando este arquivo e o `PROFILE.md`
> divergirem, o comportamento implementado vence e este arquivo deve
> ser atualizado junto com a implementação (campo *Estado* por item).
>
> **Atualização:** Fases 0–3 completas (todos os itens
> abaixo marcados `[x]`, com limites documentados nos Estados).
> Inclui
> tipo `char`, thread pools, cancelamento via `finally`,
> `TenantId` opaco + IFC multi-rótulo, deps git/registry
> (diretório e HTTP) no `pion` com solver/workspace/
> assinatura, `strict` no template de novos projetos,
> `codeAction` no LSP, DAP (`pia debug`), cache de field-index
> e de dicionários de trait, `scripts/bench.sh`,
> `scripts/coverage.sh` e `scripts/release.sh`. O baseline estava quebrado: `scripts/verify.sh`
> travava para sempre num loop infinito em
> `tests/test_backend_cli.ml` (busca de `"signature":"` comparando
> substring de 14 caracteres com uma needle de 13 e sem limite) —
> corrigido, com teste falhando rápido, e o passo `dune test` do
> verify ganhou timeout configurável (`PIA_VERIFY_TEST_TIMEOUT`).
> Bibliotecas opcionais do sistema (OpenSSL, SQLite, libsodium)
> são carregadas via `dlopen` — sem dependência de link; sem a
> biblioteca, as primitivas retornam `Err`.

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
hover/completion/definition/formatting/references/rename/
codeAction/documentSymbol, REPL persistente, cache de build),
thread pools + cancelamento estruturado, lockfile local com
deps `path` e `git` pinadas, suíte de testes extensa.

## Fase 0 — parar de sangrar

- [x] **`pia fmt` destrutivo**: o caminho AST-printer (arquivos sem
  comentários) trunca `match`/`try`, apaga corpo de closure e
  dedenta corpos de `if` (`compiler/pia_format.ml`). Corrigir para
  sempre usar o reindent por tokens (ou completar o printer) e
  adicionar teste round-trip sobre todos os exemplos.
  *Estado:* correção já estava no código (AST-printer removido,
  reindent por tokens para todos os arquivos); teste round-trip
  adicionado — todo `.pia` de `examples/`, `stdlib/` e
  `stdlib/tests/` formatado deve re-parsear e ser idempotente.
- [x] **GC workers >256**: o registro fixo faz threads acima do
  teto rodarem sem stack escaneada (objeto vivo coletável).
  Tornar o registro dinâmico ou recusar o spawn antes.
  *Estado:* registro dinâmico — slots individuais estáveis
  alocados sob demanda (diretório dobra sob o lock do parque;
  entradas de snapshot guardam geração). Sem teto de workers;
  falha fatal somente em OOM do próprio registro.
- [x] **Tasks/canais**: tabelas fixas (1024 tasks / 256 canais)
  nunca reutilizadas matam programas longos. Crescimento dinâmico
  ou reuso de slots com semântica de `await` preservada.
  *Estado:* crescimento dinâmico sem reuso de ids — tasks em
  diretório segmentado (segmentos de 64 alocados sob demanda,
  nunca movidos; teto de 262144 tasks) e canais em array com
  crescimento por dobragem sob o lock de canais (root GC aponta
  para a variável-ponteiro). Semântica de `await`/`block_on`
  inalterada.
- [x] **`pia run` encaminha argumentos** (`pia run prog.pia -- a b`)
  e **`main -> int`** vira exit code (hoje `main` só pode retornar
  `unit` e `run` executa o binário sem argv).
  *Estado:* feito. `main` aceita `unit` ou `int`, com ou sem
  `argv: list[str]` (outros retornos: `E_TYPE_RETURN` em codegen).
  `pia run <file> -- <args>...` repassa args verbatim via
  `execv` (sem shell) e propaga o exit code (128+sinal se morto
  por sinal).
- [x] **`try_parse_int`/`try_parse_float -> option`** na stdlib:
  `to_int`/`to_float` atuais abortam o processo com entrada
  inválida (inutilizável para input de usuário).
  *Estado:* feito em `std_string` sobre primitivas gated
  `__try_parse_int`/`__try_parse_float` (mesma gramática de
  `to_int`/`to_float`, `None` em vez de abortar; puras).
- [x] **Baseline verde**: `./scripts/verify.sh` + `dune test`
  antes/depois de cada mudança; goldens só mudam com justificativa.
  *Estado:* verde. Causa do travamento infinito corrigida (ver
  nota no topo). Goldens de C gerado regenerados apenas onde
  `std_io` ganhou funções novas (`eprint`/`read_all`): linhas
  removidas são exclusivamente renumeração de temporários,
  verificado por diff de multiset.

## Fase 1 — fundação para aplicações

- [x] **Erros capturáveis**: falhas de runtime (`to_int`, bounds,
  div0, overflow, chave ausente) viram `result`/`option` nas APIs
  de entrada do usuário ou exceção Pia capturável; `raise` não
  capturado em thread spawnada falha a task, não o processo;
  backtrace mínimo (função nos frames).
  *Estado:* APIs de entrada retornam `option`/`result`
  (`try_parse_*`, `std_fs`, `run_capture`, SQL); `raise` não
  capturado em task falha a task (`await`/`block_on`/`select`
  surfacing `task failed: <Exceção>`); backtrace mínimo com
  nomes qualificados Pia em falhas fatais do runtime
  (`backtrace()` + `-rdynamic`, frames de funções geradas).
  Bounds, div0 (int e float), overflow aritmético, shift fora de
  0..63, chave de map ausente e `to_int` inválido/overflow agora
  levantam a exceção capturável `__pia_runtime_error` (try com
  `case _:` captura); não capturados, falham o processo (ou a
  task, com a mensagem limpa) como qualquer raise. `pia_fail`
  duro resta só para OOM e violações de invariante interno.
- [x] **`std_fs` completo**: `exists`, `is_dir`, `list_dir`,
  `mkdir`, `remove`, `rename`, `stat`, `append`, leitura binária
  (`bytes`) e streaming por chunks — primitivas gated no mesmo
  modelo `__*` atual, com caps/efeitos inferidos.
  *Estado:* feito, incluindo `read_chunks(path, size) ->
  result[list[str], str]` (chunks lidos sob demanda no runtime,
  materializados em lista no lado Pia; limite de 64 MiB) e
  `read_bytes`. `stat` devolve `FileInfo{size,is_dir,
  modified_unix_ms}`.
- [x] **`std_time`**: relógio monotônico (ms), `sleep_ms`,
  conversão unix→data (UTC) e formatação.
  *Estado:* feito (`now_monotonic_ms`, `sleep_ms`, `DateTime`,
  `unix_to_utc` — civil proleptico, válido para negativos —
  e `format_iso_utc`).
- [x] **`std_process` com captura**: `run_capture` devolvendo
  stdout (e status), cwd/env opcionais.
  *Estado:* feito e além: `command_with_cwd`,
  `command_with_env`, `run_capture` com `CaptureResult`/
  `ProcessOutput{status, stdout}` (stderr herdado, erro de spawn
  via pipe close-on-exec vira `Err`, saída limitada a 64 MiB).
- [x] **`std_cli`**: parse de `argv` (flags `--k=v`, `-k v`,
  posicionais, `--help`) sobre `list[str]`, sem mudar o core.
  *Estado:* feito (`flag_value`/`has_flag`/`positionals`/
  `help_requested`; após `--` tudo é posicional; valor de flag
  separada por espaço também aparece em `positionals`).
- [x] **`std_io`**: `eprint` (stderr) e `read_all` de stdin.
- [x] **Refs honestas**: `*r = v` escreve no original (células) ou
  é rejeitado; exclusividade entre `&mut` vivos verificada;
  ref para campo/elemento se o modelo permitir.
  *Estado:* `*r = v` e reatribuição da variável são mutuamente
  visíveis para locais/parâmetros/globais (ref aliasa a célula
  `PValue*`); dois `&mut` de `let` simultâneos para a mesma
  variável são rejeitados (`E_BORROW`, proveniência rastreada no
  checker; escopos sequenciais permitidos). Variáveis capturadas
  por closures compartilham a célula com o ambiente (leituras,
  escritas e `&mut` sobre capturadas são mutuamente visíveis —
  verificado); exclusividade para refs escapando por
  parâmetros/retornos segue apoiada no sistema de lifetimes
  existente; ref para campo/elemento segue rejeitada
  (`E_BORROW`) por decisão de modelo (documentado).
- [x] **Linguagem do dia a dia**: `break`/`continue`, `+=`/`-=`
  (e pares), `?` de propagação para `result`/`option`, literais
  hex/binários, float `1e3`, operadores bitwise/shift, promoção
  int→float explícita onde segura.
  *Estado:* tudo feito. `break`/`continue` com rejeição fora de
  loop, em closures, `select`, `spawn_scope` e `try/finally`
  (onde quebrariam finalizadores); `+=`…`>>=` inclusive
  `*r += v`; `?` via reescrita no checker (blocos terminados em
  `return` são divergentes); `0x`/`0b`; `1e3`; bitwise/shift
  inteiros com shift fora de 0..63 como falha de runtime;
  promoção int↔float em `+ - * /`, comparações e igualdade
  (`%` e bitwise seguem inteiros).

## Fase 2 — performance e robustez do runtime

- [x] **Coleções**: hash map/set no runtime; `array` com push/reserve;
  `std_map`/`std_set` sobre os tipos nativos hash.
  *Estado:* índice hash open-addressing no runtime para `map` e
  `set` (construção deduplica via hash; `get`/`in`/index-set/
  igualdade sondam a tabela; fallback linear sem índice, ex.
  clones). Ordem de iteração preservada. Merge incremental via
  `+` entre maps segue reconstruindo por construção do valor
  imutável; `std_map`/`std_set` reimplementados sobre os tipos
  nativos `map`/`set` (mesma API pública; ordem = inserção).
  `array_push`/`array_reserve` (builtins core) com capacidade
  em `aux_index` e crescimento por cópia com dobragem,
  consistentes com o aliasing por buffer compartilhado do
  index-assign.
- [x] **Strings**: string-builder, f-string e concat lineares via
  builder, interning de literais; `std_string`/`std_json` lineares.
  *Estado:* builder linear no runtime (`StringBuilder` em
  `std_string`) e loops quentes de `std_string` migrados
  (`repeat`/`slice`/`lower`/`upper`/`replace`/`join`).
  `std_json` migrado para o builder (parse por segmentos,
  dump recursivo direto no builder, sem concat quadrático);
  f-strings montadas via `pia_builder_*` no codegen; literais
  curtos (≤128B) internados via `pia_str_lit` (tabela limitada
  com root GC registrado). A concatenação `+` crua entre strings
  segue copiando por semântica de valor — o caminho linear é o
  `StringBuilder` (documentado).
- [x] **Execução**: field-index cacheado, dicionários de trait
  cacheados, tail calls garantidas no MIR, stdlib iterativa
  (sem recursão O(n) de stack em `map/filter/sort/...`),
  mergesort/`sort_by`. Locais em stack decididamente não
  implementados (células são a representação de refs — pilha
  quebraria o aliasing).
  *Estado:* tail calls de recursão direta garantidas
  (reassign+goto após finalizadores; 2M de profundidade
  verificadas); `sort`/`sort_by` são mergesort estável.
  Cache de field-index no runtime (`pia_field`/`pia_field_set`:
  hash de nome do record + campo + aridade → índice, validado
  contra o slot atual; atômico entre workers). Locais em stack
  NÃO implementados por decisão (células são a representação de
  refs/borrow — pilha quebraria o aliasing de células); cache de
  dicionários de trait no runtime (template por nome + cópia
  rasa por chamada); `std_list` iterativa sobre buffers de
  array (`map`/`filter`/`reverse`/`flatten`/`take`/`zip`/`range`/
  `unique`/`is_sorted`/`drop`/`find` por índice — o match
  recursivo antigo copiava o resto da lista a cada passo);
  mergesorts bottom-up sobre arrays. Novos builtins core
  `to_array`/`array_to_list`. Nota: Pia não tem sintaxe para
  anotar tipos de função com 2+ parâmetros (descoberto ao
  escrever comparadores).
- [x] **Concorrência**: thread pool limitado, canais com
  backpressure opcional, `select` por condvar (não polling de
  1ms), handlers de sinal salvos/restaurados;
  cancelamento passando por `finally`/`errdefer`.
  *Estado:* backpressure (`channel_with_capacity`, bloqueio em
  send quando cheio em ambos os modos); `select` por condvar com
  contador de geração (sem polling). Pools limitados de threads:
  `spawn`/`spawn_value` rodam sobre o pool default (workers
  longevos drenando fila de tasks; tamanho via `PIA_POOL_SIZE`
  ou CPUs com teto 8) e a API `thread_pool(n)`/`pool_submit`/
  `pool_shutdown` expõe pools nomeados; workers aguardando em
  `await` ajudam a drenar a própria fila (work helping), então
  cadeias recursivas spawn+await não famintam o pool.
  Cancelamento é estruturado: levanta exceção marcadora
  (`__pia_cancelled`) que os handlers `try` pulam (catch-all não
  a engole) mas que atravessa `finally`/`errdefer` na ordem; o
  handler SIGURG só interrompe syscalls bloqueantes (cheque de
  cancelamento seguro acontece fora do handler, ex. no loop de
  `nanosleep`). Resta apenas o handler de sinal global mantido
  (SIGURG) como mecanismo de interrupção, com disposição
  anterior salva na instalação e restaurada no exit
  (`pia_gc_restore_signals`, junto de SIGUSR2/SIGPIPE).
- [x] **Assurance**: TSan no CI, fuzzing com corpus
  (lexer/parser/checker → C válido), property tests
  (JSON/sort/maps/serialize round-trips), benchmarks de runtime
  com orçamento, cobertura.
  *Estado:* TSan no CI (`scripts/tsan.sh` + job) e limpo no
  exemplo de concorrência (races de contadores/slots corrigidas
  com atomics; scans conservadores do GC anotados); fuzz smoke
  por mutação sobre fontes reais + token-soup no teste de
  linguagem; property tests determinísticos em
  `stdlib/tests/property_test.pia` (sort, JSON, serialize, map
  vs modelo). Benchmarks com orçamento (`scripts/bench.sh`:
  fases do `compile_time` + runs end-to-end com teto generoso
  por fase, `PIA_BENCH_BUDGET_MS`; ligado ao CI) e cobertura
  (`scripts/coverage.sh`: gcov sobre os 5 arquivos do runtime C
  exercitados por 7 exemplos via `$CC --coverage` com cache
  isolado; relatório percentual por arquivo, ~23% no
  subconjunto atual).

## Fase 3 — rede, ecossistema, plataforma

- [x] **TLS** no cliente HTTP e servidor HTTP reutilizável
  (roteamento sobre `std_net`), UDP, timeouts configuráveis,
  I/O não-bloqueante integrado a `select` (`readable`).
  *Estado:* servidor HTTP reutilizável (`http_serve`), UDP
  completo (bind/send_to/recv_from/close), timeouts de socket
  (`set_timeout` em ms; 0 = sem timeout), TLS cliente E servidor
  (`tls_connect`/`tls_listen`/`tls_accept`, `https_get/post`,
  `https_serve`) via libssl carregada por `dlopen`. Sem
  verificação de certificado configurada (canal criptografado
  (corrigido: `tls_connect_verified` com CA do sistema +
  verificação de hostname/SNI — rejeita self-signed; o
  `tls_connect` original segue documentado como não
  autenticado). Roteamento: `http_serve_routes`/`http_dispatch`
  em `std_net` (rotas exatas/prefixo `*`/método ou `*`, 404
  fallback). I/O não-bloqueante: `poll_readable` (poll(2)
  gated) para loops de prontidão; e caso de socket no
  próprio `select`: `case s = readable(sock):` vinculado ao
  Socket pronto (poll por caso; 0ms com default, poll curto
  bloqueante sem default). Escopo v1: `Socket` puro (TLS
  sockets futuros).
- [x] **Executor SQL** sobre `TrustedSqlString` (params tipados),
  começando por SQLite via primitivas gated.
  *Estado:* feito via libsqlite3 (`dlopen`): `execute` (linhas
  afetadas) e `query` (células TEXT, NULL → `""`), parâmetros
  como TEXT com validação de contagem, statement único, busy
  timeout de 5s. Params tipados adicionados: `SqlParam`
  (`SqlText`/`SqlInt`/`SqlReal`/`SqlNull`) com binding real via
  `sqlite3_bind_*` (`prepare_typed`/`execute_typed`/
  `query_typed`); células de resultado seguem TEXT (NULL→`""`).
- [x] **Crypto para programas**: streaming SHA-256/AEAD, HKDF,
  Argon2id, Ed25519 sign/verify, X25519, zeroização de segredos.
  *Estado:* feito — streaming SHA-256 e ChaCha20-Poly1305
  (byte-idênticos ao one-shot), HKDF RFC 5869, Argon2id via
  libsodium `crypto_pwhash`, Ed25519 sign/verify/keypair e
  X25519 via EVP/dlopen, `wipe_text`/`wipe_bytes`.
- [x] **Texto Unicode**: iteração por codepoint em `std_string`,
  validação UTF-8, case mapping além de ASCII, tipo `char`.
  *Estado:* `codepoints`/`char_count`/`utf8_valid`/
  `from_codepoints` (validação completa: overlong, surrogates,
  >U+10FFFF) e `lower_unicode`/`upper_unicode` (ASCII, Latin-1,
  Latin Extended-A alternante, Grego, Cirílico; sem mappings
  contextuais como sigma final). Tipo `char` adicionado:
  literal `'a'`/`'\n'`/`'\x41'`/`'\u{1F600}'` (distinguido de
  lifetime quotes no lexer), padrões de match e builtins
  `to_char` (option)/`char_code`/`char_at` (UTF-8 estrito)/
  `chars` (lossy U+FFFD)/`char_lower`/`char_upper`; apagado
  para codepoint `int` no runtime, distinto no checker.
- [x] **`pion` fases 2+**: fontes git/registry pinadas, solver de
  versão, `add/remove/update`, assinatura de pacote, vendor como
  fonte preferencial; workspace multi-target no `pia.toml`.
  *Estado:* `add`/`remove`/`update` para dependências `path`
  e `git` (edição textual do manifesto + relock, com validação
  de nome/caminho/módulo). Fontes git: `{ git = url, rev =
  sha|branch|tag }` ou `pia pion add nome git:url[@rev]`;
  clone/checkout via CLI `git` num cache por rev
  (`PIA_PION_CACHE` ou `~/.cache/pion/<nome>/<rev>`), lock com
  `source.kind="git"` + url + sha resolvido, mesmos checksums
  e resolução transitiva das deps `path`; `update` repina
  branches (fetch + fast-forward). Registry HTTP estático:
  valores `http(s)://` buscam índice (`<base>/<nome>/index.txt`)
  e manifestos de arquivos (`<versão>.files`) via curl para um
  espelho em cache (`registry-http/<sha256(base)>`, TTL de
  índice via `PIA_REGISTRY_TTL_SECS`), resolvendo pelo mesmo
  solver local. Solver com interseção: requisitos registry do
  mesmo nome acumulam e a resolução combinada (maior versão
  satisfazendo todos) substitui a entrada anterior quando
  diverge — busca limitada (entradas transitivas da versão
  substituída podem persistir; documentado). Registry (v1 por diretório):
  `{ version = req, registry = "default"|dir }` ou
  `pion add nome registry:req[@dir]`, layout
  `<registry>/<nome>/<versão>/`, solver mínimo (exato,
  wildcard `1.2.x`, caret, tilde, comparadores) escolhendo o
  maior satisfazendo. Workspace: `[workspace] members` agrega
  deps dos membros num único lock de raiz. Assinatura de lock:
  `pion sign <seedfile>` (Ed25519 sobre os bytes exatos);
  verify/loader exigem `PIA_PION_TRUSTED_KEY` quando
  `pia.lock.sig` existe. Vendor preferencial: árvore vendored
  com checksums batendo vira a raiz de resolução (offline).
  Resta como futuro apenas busca com backtracking completo
  entre deps transitivas (o retry atual é limitado à
  interseção de requisitos do mesmo nome).
- [x] **Portabilidade/distribuição**: Linux é a única plataforma
  alvo (decisão do mantenedor: sem versões Windows/macOS — CI
  só Ubuntu, runtime POSIX/Linux); binário de release via
  `scripts/release.sh`, runtime pré-compilado
  (`libpia_runtime.a`) e objetos por módulo com versão de ABI;
  debugger DAP (`pia debug`) consumindo hooks de statement.
  *Estado:* runtime instalável via `dune install` (unidades C
  sob `runtime/`), CI apenas em Ubuntu (gcc/clang × OCaml
  4.14/5.2) mais jobs de sanitizers. Release: `scripts/release.sh`
  produz `dist/pia-<versão>-linux-<arch>.tar.gz` (binário +
  `libpia_runtime.a` + headers/fontes + stdlib, com sha256;
  publicação do artefato é ação do mantenedor);
  `PIA_RUNTIME_ABI_VERSION` em `pia_runtime.h` versiona
  headers/objetos. DAP implementado: builds `--debug` emitem
  `pia_debug_stmt` por statement espaçado; `pia debug` é o
  adapter (breakpoints/continue/step/stackTrace de 1 frame,
  stdout do programa como eventos de output; só a main task é
  hookada no v1, `stepOut` aproxima `STEP`). Publicar o
  artefato (upload) é ação do mantenedor fora do repo.
- [x] **Segurança por padrão**: `--strict` como perfil default
  (ADR 0005, migrado), grants de privilégio em runtime para
  valores dinâmicos, IFC multi-rótulo e separação por tenant
  em tempo de compilação via tipos singleton por literal.
  *Estado:* strict é o default global (migrado: exemplos,
  stdlib e testes declaram envelopes de módulo com os conjuntos
  inferidos exatos; opt-out explícito via `[policy] strict =
  false` no projeto — precedência explícita no loader;
  template do `pion init` já nasce estrito). Harnesses de
  snippet usam opções não-strict explícitas; REPL idem; LSP
  segue o CLI. `TenantId` opaco:
  cunhagem só via `std_security` (`tenant_id`/`tenant_same`/
  `tenant_scoped_for`), pareamento explícito tenant↔valor.
  IFC multi-rótulo implementado: rótulos são conjuntos
  (join = união; `Secret[TenantScoped[T]]` preserva ambos).
  Grants dinâmicos implementados: `std_security.has_grant`
  sobre `PIA_GRANTS` do host (default deny). Separação por
  tenant em tempo de compilação implementada via tipos
  singleton: `tenant_id("acme")` com literal recebe o tipo
  nominal `TenantId$acme`; `tenant_scoped_for` produz
  `Scoped[Tenant, T]` e o sink `open_for_tenant` unifica o
  argumento tenant com o parâmetro do rótulo — parear tenant
  errado (outro literal ou `TenantId` dinâmico/plain) é erro
  de compilação (`expected TenantId$acme, got
  TenantId$globex`). Unificação direcional: singleton flui
  para slots plain `TenantId` (`tenant_same` segue
  funcionando), nunca o inverso. Limite documentado: tenants
  são nomeados por literal em tempo de compilação; ids
  dinâmicos usam `tenant_same` em runtime.

## Exemplos de features pendentes

Sketches comentados do comportamento desejado para features
ainda não implementadas estão em `examples/pending/`. Já
promovidos a exemplos reais: tipo `char` (`char_tour.pia`),
thread pool (`thread_pool.pia`), cancelamento via `finally`
(`cancel_finally.pia`), `TenantId` (`tenant_ifc.pia`), fontes
git/registry no `pion` (sem exemplo `.pia` — é CLI/manifesto) e
`strict` no template do `pion init`. Resta como sketch: o
DAP (debugger; `codeAction` já foi implementado no LSP).
`mergesort.pia` nessa pasta é executável hoje.

## Tooling (contínuo)

- [x] LSP: `rename`, `references`, `formatting`, `codeAction`,
  `documentSymbol`.
  *Estado:* `rename` (edições no documento atual; fallback por
  palavra em call sites), `references` (ocorrências no documento,
  `includeDeclaration` respeitado), `formatting` (reindentador
  de tokens, edição de documento inteiro), `documentSymbol` e
  `codeAction` implementados. O `codeAction` oferece a ação de
  fonte `Format document` e o quickfix `Remove unused import`
  (binding de ocorrência única, aliases respeitados, interseção
  com range/diagnósticos e filtro `context.only`); fixes ligadas
  a diagnósticos estruturados do checker são futuras.
- [x] REPL: history/completion, execução incremental via cache,
  `:type`/`:help`, multiline (brackets/blocks/defs/operadores).
  *Estado:* `:type <expr>` (sonda tipada no contexto da sessão) e
  `:help`; histórico persistente (`~/.pia_repl_history`,
  `PIA_REPL_HISTORY`) com navegação ↑/↓ e TAB completion
  (keywords + sessão + histórico) em tty via editor raw-mode;
  avaliações usam o cache de build content-addressed.
- [x] `pia test`: timeout, filtro por nome, paralelo, fixtures.
  *Estado:* `--timeout <secs>` (SIGKILL + status 124), `--filter
  <substr>` e `-j <jobs>` (workers com contagem via pipe);
  fixtures seguem sendo os arquivos `*_test.pia` descobertos
  (sem diretório de fixtures dedicado).
- [x] `pia watch`: observar o grafo de imports, não só o entry file.
  *Estado:* conjunto vigiado recomputado a cada poll a partir
  dos imports parseados (resolução relativa com precedência do
  loader); mudanças no grafo também dispararam a ação.
- [x] Diagnósticos: spans em expressões, testes que assertam
  span/caret, recovery no parser.
  *Estado:* testes de span/caret para erros de lexer/parser/tipo
  e recovery multi-erro por função cobertos; erros do checker
  ancoram no statement corrente e, por subexpressão, no span
  do nó sendo checado (parser registra span de início para
  cada nó via tabela lateral por identidade física — sem
  embrulhar a AST; miss por GC-move degrada para o span do
  statement, nunca crash).

## Livros de divergência doc × código (corrigir junto)

- [x] `ARCHITECTURE_REVIEW.md` é histórico (sem GC/LSP/async) — marcar
  ou reescrever o §4/§7.
  *Estado:* nota de superação no topo (inclui LSP); seções
  permanecem como registro histórico assinalado.
- [x] `PROFILE.md`: `1e3` (corrigido pelo lexer na Fase 1), fallback
  `rand` do `__random_int` (runtime é fail-closed), caminho
  `test/test_pia.ml`, contradição `fn[T]`.
  *Estado:* todos corrigidos; `PROFILE.md` atualizado junto
  (primitivas novas, refs por célula, tabelas dinâmicas, falha
  de task, canais limitados, tail calls, backtrace, promoção).
- [x] `ROADMAP.md` §Tooling ("resta LSP incremental/cache") — feito.
  *Estado:* §Tooling corrigido.
- [x] `README.md`: caminhos `compiler/check_driver.ml`/`c_runtime.ml`
  inexistentes; CLI sem `pion`/`keygen`.
  *Estado:* caminhos reais e linhas `pion`/`keygen` + sintaxe de
  `pia run --` adicionadas; `stdlib/README.md` atualizado com as
  APIs novas de todas as bibliotecas alteradas.
