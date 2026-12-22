# Roadmap — organização e completude da linguagem

Este documento é o plano de organização (ver `docs/adr/`) e a
matriz do que falta para a linguagem estar completa. O perfil
implementado continua sendo `docs/PROFILE.md` + testes.

## Feito (reestruturação incremental, ADR 0001)

- Baseline: goldens de contrato `.piai` para os 13 exemplos
  (`tests/golden/contracts/`), script `scripts/verify.sh`.
- Estado global confinado em `Check_session` (span, unseal,
  contadores de frescor MIR/SSA, contador de type-vars);
  `begin_compilation` é o ponto único de reset por compilação.
- God modules divididos por responsabilidade, goldens
  byte-idênticos ao final (606 checks; 598 após remover os
  testes de `Phase`/`Pipeline`/`Reserved` e de `Result_ext`):
  - `compiler/middle/mir/` — 11 módulos por passada (types,
    analysis, lower, fold, optimize, inline_named, ssa, dce,
    mono, convert, erase); a fachada `mir.ml` foi eliminada e
    os consumidores referenciam os módulos diretamente;
  - `compiler/semantic/infer/` — `Check_registry`, `Check_resolve`,
    `Check_traits`, `Check_synthetic` extraídos;
  - `compiler/backends/c99/` — `Cgen_emitter`, `Cgen_mono`,
    `Cgen_decls` extraídos;
  - `bin/` — um `cli_<comando>.ml` por comando, `main.ml` fino;
  - `tests/` — harness comum (`tests/support/`) e suites por tema
    (`test_core_types`, `test_language`, `test_generics`,
    `test_traits`, `test_constraints`, `test_functions`,
    `test_backend_cli`).
- Consolidação anti-fragmentação (ADR 0001, adendo): as fachadas
  `Env`/`Subst`/`Unify` e `semantic/types/check_literal` foram
  fundidas em `Check_types`; a pasta `semantic/types/` foi
  removida; `Mir_order` fundiu-se em `Mir_analysis`. Nenhuma
  divisão por tamanho a partir daqui — os núcleos recursivos
  restantes exigem contexto único, não cortes.
- Fachadas de re-export eliminadas: `Phase`/`Pipeline`/`Reserved`
  removidos; `mir.ml`/`mir.mli`, `check.mli` e `cgen.mli`
  apagados, com todos os consumidores migrados para os módulos
  de passada/responsabilidade (`grep "^include "` em
  `compiler/` → vazio). Os núcleos `Check` e `Cgen` continuam
  como módulos reais via `open` interno.
- Micro-módulos auditados por conteúdo: `Result_ext` removido;
  `Check_driver_pure`/`Check_modules` fundidos (helpers para as
  folhas `Check_resolve`/`Check_types`, sem ciclo);
  `check_imports` fundido em `Check_registration`; `options`
  unificado em `Check_session`; drivers renomeados
  `Driver`/`Loader`/`Checker`; pastas de módulo único achatadas
  (`semantic/`: 9 → 5 subpastas). `.mli` pequenos restantes são
  interfaces de implementações reais (lexer, parser, sha256,
  source_file, pattern_util…).
- **`print`/`secure_log` fora do core** (modelo `stdio.h`): biblioteca
  `std_io` em fonte Pia sobre primitivas internas `__print`/`__secure_log`
  (só resolvidas em `std_io`); import explícito obrigatório, sink de
  `secret` preservado no call site — ver `docs/CORE.md` §5b. O checker
  passou a registar tipos sintéticos dos callees de chamadas diretas
  (lacuna pré-existente em chamadas genéricas cross-module).

## Fundação restante (antes de linguagem nova)

1. **Contexto de inferência** — o núcleo recursivo de `check.ml`
   (`check_expression_raw` e suas ~60 ramificações) e o cluster
   `gen_*` de `cgen.ml` só se dividem com um contexto único
   (functor/record de serviços, como `Check_patterns.Make`),
   não por corte de texto. Feito o primeiro passo: `Check_context.t`
   (módulo, função enclosing, aliases, registry) é threaded por todo
   o grupo recursivo com `vars` separado por escopo, e sub-contextos
   de closure via `with_function_info` — comportamento e goldens
   inalterados. O cluster de operadores (`check_binary`/`check_unary`/
   `check_index`/`check_field`) já foi extraído para o functor de
   serviços `Check_operators.Make` (serviços `check_expression` e
   `checked_kind_dispatch` injetados via células instaladas pelo host,
   como `Check_patterns.Make`); `check.ml` caiu de 2949 para 2727
   linhas sem mudança de comportamento. O cluster de chamadas
   (`check_call` e família, builtin calls, argument checking) seguiu
   para `Check_calls.Make` (serviços: checker recursivo, dispatch de
   kinds, construtores); `check.ml` caiu para 1491 linhas. O cluster
   de closures (`check_closure`/`check_recursive_closure`/
   `check_closure_defaults`) seguiu para `Check_closures.Make`
   (serviços: checker recursivo e `check_block`); `check.ml` caiu
   para 1323 linhas. O cluster de construtores (`check_constructor`
   e família, records/enums/exceções/named payloads/module targets)
   seguiu para `Check_constructors.Make` (serviço: checker recursivo;
   arity via o functor irmão `Check_calls`); `check.ml` caiu para
   859 linhas. O cluster de statements (`check_statement`/
   `check_block`/`check_match`/`check_variable`/builtin values) seguiu
   para `Check_statements.Make` (serviços: checker recursivo +
   delegados diretos aos functors irmãos; `check_block` re-exportado
   pelo host); `check.ml` caiu para 348 linhas — restam só o dispatch
   de expressões, dispatch de kinds, células e instanciações. No
   backend, `Cgen_context.t` (emitter/registry/módulo) foi threaded
   pelo cluster `gen_*` e o driver por-função/módulo/programa
   (`emit_function_named`…`generate`) foi extraído para
   `Cgen_driver.Make`; `cgen.ml` caiu de 1577 para 1373 linhas. A
   emissão de chamadas MIR (`gen_mir_named_call`/`gen_mir_call`/
   `gen_mir_indirect_call`/`emit_named_call_result`/
   `render_dictionary_from_key`) seguiu para `Cgen_calls.Make`
   (serviços: emissão geral de expressões MIR e literais via célula);
   `cgen.ml` caiu para 1060 linhas. A emissão de match/try/blocos/
   statements MIR seguiu para `Cgen_statements.Make` (serviços:
   emissão geral de expressões via célula e pattern emission por
   delegação direta); `cgen.ml` caiu para 752 linhas. A emissão
   central de expressões MIR e closures (`gen_mir_expression`/
   `gen_mir_binary`/`gen_closure`/`emit_converted_closure`) seguiu
   para `Cgen_expressions.Make` (serviços delegados diretos a
   calls/statements/literals); `cgen.ml` caiu para 506 linhas —
   restam no host instanciações, dispatch emitters de kinds/traits e
   a cola de build, e a divisão do cluster `gen_*` está encerrada.
2. **IR tipado** — tipo da expressão dentro do nó, aposentar a
   tabela por identidade física de `Check_types` e os roundtrips
   HIR↔AST; `Cgen` consome MIR, não o registry.
   Passos feitos: o pipeline MIR roda uma única vez por expressão
   (`gen_expression` termina em `gen_mir_expression` sobre nós
   `Mir_types.mir_expression` — literal/variable/constructor/
   list/tuple/field/binary/unary/index/raise diretos, demais
   formas via conversão apenas da subárvore para o terminal Ast
   `emit_processed_expression`, sem re-pipeline); guards e corpos
   de `gen_match` seguem o mesmo caminho (pipeline completo no
   preparo, emissão MIR direta via `MakeMirGuard` e
   `emit_mir_statement`/`emit_mir_block_value`, fallback por
   conversão só para `Phi`); `emit_block_value` emite o scan de
   blocos direto de statements MIR. Arms MIR diretos agora
   cobrem também `Call`/`CallIndirect`/`Conditional`
   (`gen_mir_call`/`gen_mir_named_call` compartilhando
   `emit_named_call_result` e `render_dictionary_from_key` com o
   caminho Ast), `Match`/`Try`/`FString`/`Closure`/
   `TryFinally` (`prepare_mir_cases` extraído de `gen_match` e
   reutilizado pelos arms MIR; `Closure` converte só o decl para
   `gen_closure`; `format` de `TryFinally` espelha o functor Ast
   com escopos de finalizer unificados em statements MIR).
   `gen_mir_expression` é exaustivo sobre os nós MIR — o fallback
   por conversão e o terminal `emit_processed_expression` foram
   aposentados. Saída em C idêntica, exceto nomes SSA com menos
   prefixos redundantes em `matching`/`nested_modules`. O emitter
   Ast de statements foi aposentado em seguida: `Phi` emite direto
   (leitura da célula-alvo), corpos de closure passam pelo
   pipeline MIR de bloco (`finish_mir_block`) sem roundtrip por
   Ast, e `emit_statement_ast`/`emit_block_ast`/`gen_binary`/
   `gen_call`/`gen_named_call`/`gen_indirect_call` (versões Ast)
   foram removidos do `cgen.ml` — não há mais nenhum `Hir.to_ast`
   no backend. Dois usos da tabela aposentados em seguida:
   valores de módulo são baixados para `Hir` tipado já no checker
   (`checked_value_hir` — o codegen não reconsulta a tabela nesse
   caminho) e `Hir.to_ast` não registra mais tipos na tabela
   (stripping Hir→Ast é só estrutural; sem chamadores em
   produção). Em seguida, corpos de função também são baixados
   para `Hir` tipado no checker (`checked_function_body_hir`) e
   emitidos por `emit_block_value_hir` sem `Hir.lower`; os
   candidatos de inline em `cgen_mono` consomem o mesmo campo
   (e `checked_value_hir`), e as entradas Ast mortas
   (`gen_expression_ast`, `prepare_block_mir`, `emit_block_value`
   Ast) foram removidas — não há nenhum `Hir.lower` restante em
   `compiler/backends`. Literais não leem mais a tabela no
   `fill_synthetic_types` (tipo determinístico via
   `literal_type`, inclusive como argumentos de chamada). Resta
   aposentar a tabela por identidade física de `Check_types` no
   checker (`Hir.lower` genérico anexa `type_` via
   `expression_type` nos pontos de attach do checker; a síntese
   agora só lê a tabela no lookup genérico do topo do fill para
   construtos ainda não derivados — literais, f-strings e
   comparações/lógica (tipos determinísticos), variáveis locais
   via `vars` threaded (checadas primeiro, como no checker),
   variáveis qualificadas, callees não-genéricas de
   registry/builtins, `List`/`Tuple`, argumentos de chamada, o
   fallback de callee genérica/indireta (reconstruído de
   `TFun (argument_types, type_)`), aritmética binária/unária,
   `Conditional` e `Index` (tipos derivados dos filhos já
   preenchidos), `Field` (campo resolvido no tipo do registro
   filho com substituição dos parâmetros genéricos) e
   construtores `Constructor`/`ConstructorValue` (via
   `synthetic_constructor_type`) já derivam seus tipos sem
   consultar a tabela). Os construtos restantes também derivam sem
   consultar a tabela: `Call`/`CallIndirect` via instanciação estrutural
   do callee (locals, genéricos registrados com variáveis de esquema
   frescas, builtins, construtores e callees closure preenchidos antes
   de finalizar o resultado) unificada com os tipos dos argumentos
   preenchidos ligando só variáveis frescas (nunca variáveis nomeadas de
   esquema); `Closure` via anotações resolvidas no ambiente de type
   params do enclosing (threaded `type_env` pelo fill) e valor do corpo;
   `Match`/`Try`/`TryFinally` via tipos-valor dos cases/blocos fluindo
   por uma variável resultado compartilhada (último `Expr` do bloco
   preenchido com o tipo-valor esperado); `Raise` registra o tipo
   esperado. O fill agora threads variáveis por statements (`Let`,
   loop vars, pattern vars via `Patterns.check_pattern`), espelhando o
   escopo do checker. A tabela por identidade física foi aposentada:
   o pass sintético constrói Hir tipado estruturalmente
   (`typed_expression`/`typed_statements` retornam `(ty * Hir)` com o
   tipo derivado em cada nó), os call sites de produção
   (`checked_function_body_hir`/`checked_value_hir`) consomem esse Hir
   após o checking completo, `Hir.lower` não lê mais a tabela
   (`type_ = None` para Ast não-checado) e a API da tabela foi removida
   de `Check_types`/loader. O contexto único de inferência foi
   introduzido (ver item 1), assim como o contexto de emissão do
   backend e a extração do driver (`Cgen_driver.Make`); resta dividir
   `check_expression_raw` e o restante do cluster `gen_*` em
   módulos-functor sobre esses contextos.
3. **Pipeline real** — resultados tipados por estágio no lugar de
   exceções como fluxo. Feito no driver: estágios `check_stage` →
   `contract_stage`/`root_module_stage` → `compile_stage` retornam
   `stage_result` e compõem via `bind_stage`/`map_stage`, com um único
   ponto de conversão exceção→diagnósticos (`stage`); o `fail` que
   escapava no estágio de contrato virou `Error` tipado. Os estágios
   internos do loader também são tipados agora (`lex_parse_stage`,
   `read_parse_stage`, `contract_stage`, `collect_stage` com
   curto-circuito em erros duros e acumulação de erros de parse,
   `check_modules_stage`); a API de exceção permanece como wrapper
   compatível sobre o estágio.
   (`Phase`/`Pipeline`/`Reserved` já foram removidos, junto com
   as fachadas `Mir`/`Check`/`Cgen`, a duplicação de
   `Driver.options`/`Pia_driver.options` — hoje um só tipo em
   `Check_session` — e a colisão de nomes dos três drivers:
   `Driver`/`Loader`/`Checker` — ver ADR 0001.)
4. **Runtime** — GC conservador implementado (ADR 0002: registro
   em `pia_xmalloc`, raízes de globais de módulo + frames de exceção
   + scan da stack C, free total via `atexit`; leak-check ligado no
   CI com `detect_leaks=1`). `-Wall -Wextra -Werror -pedantic`
   já é gate (teste em `test_backend_cli`, CI e `scripts/verify.sh`)
   para o runtime e todo C gerado. Runtime dividido por
   subsistema: GC (`pia_runtime_gc.c`), dicionários de traits
   (`pia_runtime_dict.c`), valores/clone/aritmética
   (`pia_runtime_values.c`), strings/render/conversões
   (`pia_runtime_strings.c`) e núcleo (`pia_runtime.c`: falhas,
   primitivas gated, print, raise); `pia_runtime_internal.h`
   declara os helpers compartilhados. Build/verify/CI compilam
   os cinco arquivos.
5. **Compilação separada** — `.piai` consumível implementado:
   loader reconstrói AST sintética do contrato quando só há
   `.piai` (schema 0.1, único aceito); itens incluem exceções,
   traits com impls/agrupados e defaults como árvore JSON sobre o
   subconjunto reconstruível; `pia build --object` compila um
   módulo para `.o` e o build do importador linka os objetos dos
   módulos-contrato (construtores declarados por protótipo no
   importador, definidos no `.o`; infra compartilhada como
   símbolos fracos `PIA_WEAK`).
   Instanciações novas de genéricos não-restritos de contrato linkam
   via thunks fracos no importador delegando à original com type
   erasure do `.o`. Lockfile fase 1 implementado: `pia.toml`/`pia.lock`
   com deps `path`, checksums verificados no check/build, grants por
   verbo validados e subcomandos de pacote removidos do binário em 0.0.1 (ferramenta externa futura; ver docs/PACKAGES.md); resta
   registry/git, escopos em runtime, vendor e assinatura.

## Completude da linguagem (ordem de dependência)

Cada item exige RFC em `docs/rfcs/`, gramática, checker, IR,
C99/runtime, contrato, `PROFILE.md` e goldens (positivos e
negativos) antes de ser declarado implementado:

1. Exaustividade completa de padrões + avisos de caso inalcançável.
   Feito: utilidade de matrizes (Maranget) sobre os patterns checados
   — exaustividade é "wildcard não-útil" e redundância é "nenhum root
   do case é útil" contra os cases não-guardados anteriores; cobre
   união de casos, escalares sem wildcard (não-exaustivos), tuplas por
   combinações e or-patterns aninhados.
2. Traits completos: coerência exata global de impls (duplicata entre
   módulos e contra contratos, via resolução de traits por aliases de
   import; sem regra de órfão), defaults de métodos de trait (corpo
   default no trait, sintetizado no impl com substituição
   Self/params/associados; contrato codifica o subconjunto
   reconstruível de statements), defaults de associados (`type Item =
   T`/`= Self`, sintetizados no impl omitente; contrato renderiza
   `{name,default}`), métodos genéricos de trait (`def m[U](...)`
   com dispatch por instanciação via função erased; params casam por
   nome; constraints em type params de método), GATs (`type Item[U]`, projeções
   `Self::Item[U]`/`X::Item[U]` como aplicações nomeadas expandidas
   via associados do impl), `where`/constraints em closures `fn[T]`
   (tipo `TFunGeneric`, instanciação por chamada com dicionários;
   partial de closure constrained rejeitado), `where`/bracket em
   records/enums (`record Box[T] where T: Show:` — validação pós-traits,
   enforcement em construtores diretos, campos/payloads da definição e
   assinaturas genéricas; contrato renderiza/reconstrói por tipo) —
   isolados em `Check_traits`.
3. Segurança tipada: `Secret[T]`/`Untrusted[T]`/`TenantScoped` e
   tipos-sink (`SafeHtml`, `TrustedSqlString`, `ShellCommand`…)
   como tipos stdlib + fluxo IFC como lattice no IR; grants e
   atenuação de capacidades em runtime.
4. Trust criptográfico: verificação real de assinatura sobre o
   hash do `.piai`, raízes, revogação (ADR 0003, item 3).
5. Async/spawn: modelo decidido (ADR 0004, concorrência
   estruturada cooperativa); implementados `spawn`/`block_on`,
   `spawn_value`/`await` (futures com valores), `spawn_scope:`
   (join estruturado), canais não-bloqueantes e açúcar
   `async def`; paralelismo real implementado após auditoria do
   GC (mutex + coleta stop-the-world com safepoints + exn
   thread-local), com fallback cooperativo via
   `PIA_COOPERATIVE=1`; recv bloqueante integrado ao scheduler
   (`recv_blocking`/`close`) e `select` sobre canais/futuros
   implementados.
6. `unsafe`/FFI: fatia mínima implementada (`extern def` + bloco `with unsafe: Unsafe:` + handles `opaque`, contratos com `extern`); serialização segura mínima implementada (`serialize`/`deserialize[T]` com schema, rejeitando secret/linear/opaque/funções; cases `Some`/`Ok` etc. fazem round-trip e são construíveis via forma qualificada `Tipo.Some(...)`).
7. Ownership: fatia `#[linear]` + regiões `borrow x:` + tracking flow-sensitive por binding (frames de escopo, joins de `if`/`match`/condicional/`and`-`or`, drop-check por bloco) implementadas; borrow nomeado e `&mut`-style (`borrow mut x as nome:`) e lifetimes tipados em assinaturas/contratos e posições de tipo (referências `&'a T`/`&'a mut T` com criação/deref/atribuição por campo, índice e valor inteiro e containment no retorno) e lifetimes em tipos nomeados genéricos (`Box['a, T]`) implementados.

## Tooling

Feito: `pia fmt` reindentador canônico via tokens do lexer
(idempotente, preserva comentários; sem reescrita de sintaxe),
recuperação multi-erro em granularidade de função/módulo/
dependência, `pia lsp` mínimo (diagnósticos via checker,
sincronização full, hover textual por declaração/comentário),
`pia doc` com seções por item a partir de comentários `--`,
REPL persistente por acumulação de declarações, smoke de
robustez tipo-fuzz do frontend no harness. Source maps MIR→C:
sidecar `<name>.exe.c.map.json` por build, com linhas geradas exatas
por statement (buffers principal/auxiliar/segmentos de closure
rastreados no emitter).
Resta: pretty-printer sobre a AST (o `fmt` atual é reindentador
por tokens); rename/references/codeAction/documentSymbol no LSP já
implementados,
REPL com expressões multiline. Linux é a única plataforma alvo
(sem versões Windows/macOS). Sync incremental do LSP e cache de build
content-addressed já estão implementados (ver `PROFILE.md`).
