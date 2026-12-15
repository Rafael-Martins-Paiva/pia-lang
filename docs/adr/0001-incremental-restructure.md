# ADR 0001 — Reestruturação incremental, sem big-bang

Status: aceito e em execução.

## Contexto

O compilador concentrava responsabilidades em god modules
(`check.ml` 4.360 linhas, `mir.ml` 4.685, `cgen.ml` 2.015,
`tests/test_pia.ml` 6.245, `bin/main.ml` 827), estado global
espalhado em `ref`s e um pipeline declarativo (`Phase`/`Pipeline`/
`Reserved`) não conectado ao fluxo real. Cada feature nova tocava
6–8 arquivos (token → AST → checker → HIR → MIR → Cgen → contract
→ teste monolítico).

## Decisão

Reorganizar de forma incremental, preservando comportamento:

1. **Baseline travada antes de mover código** — goldens de saída,
   C gerado e contrato `.piai` para todos os exemplos
   (`tests/golden/{outputs,generated_c,contracts}`), conferidos por
   `dune test` e por `scripts/verify.sh`.
2. **Estado de compilação confinado** — `Check_session` é o único
   dono dos `ref`s de span atual, lista de unseal, contadores de
   frescor (MIR/SSA) e contador de type-vars. Threading completo
   por assinatura é o passo seguinte.
3. **Divisão por responsabilidade com fachadas de compatibilidade**
   — os `.mli` públicos (`Check`, `Mir`, `Cgen`, `Pia`) não mudam;
   os `.ml` viram `include` de módulos por passada/responsabilidade:
   `Mir_types/Mir_analysis/Mir_lower/Mir_fold/Mir_optimize/
   Mir_inline_named/Mir_ssa/Mir_dce/Mir_mono/Mir_convert/Mir_erase/
   Mir_order`, `Check_registry/Check_resolve/Check_traits/
   Check_synthetic`, `Cgen_emitter/Cgen_mono/Cgen_decls`,
   `bin/cli_*` por comando, testes por tema com harness comum.
4. **Sem mudança semântica por etapa** — cada divisão é conferida
   por `dune test --force` (606 checks) e goldens byte-a-byte.

## Consequências

- Uma feature nova declara em qual módulo entra; não existe mais
  "editar o arquivo grande" como resposta padrão.
- Restam três núcleos mutuamente recursivos que não se dividem por
  corte simples — inferência (`check.ml`, núcleo `check_expression`),
  emissão (`cgen.ml`, cluster `gen_*`) e o pipeline real
  (exceções `Check_error/Parse_error/Lexer_error` como fluxo).
  Dividí-los exige um contexto/functor único, não cortes de texto;
  ver `docs/ROADMAP.md`.
- `Phase`/`Pipeline`/`Reserved` foram **removidos** (módulos,
  re-exports em `Pia`, `Driver.pipeline` e os testes
  `test_pipeline`/`test_reserved`): eram scaffolding decorativo,
  não o pipeline real.
- Os tipos `Driver.options`/`Pia_driver.options` foram unificados
  em `Check_session.options` (labels migrados para
  `Check_session.*` no CLI e nos testes).
- Os três "drivers" foram renomeados por papel: `Driver`
  (fachada pública), `Loader` (carga de fontes/deps, ex-
  `Pia_driver`) e `Checker` (orquestração semântica, ex-
  `Check_driver`).

## Adendo — consolidação anti-fragmentação

Dividir por tamanho troca um monólito por uma rede de
micro-arquivos com acoplamento escondido via re-exports; isso
**não** é o objetivo. Regras a partir desta decisão:

- Nenhuma divisão nova sem responsabilidade própria demonstrável
  (passada com teste próprio, subsistema com fronteira real).
  Os núcleos recursivos restantes (`check.ml`, cluster `gen_*`
  do `cgen.ml`) não serão cortados por tamanho — exigem contexto
  único (item 1 do roadmap).
- Fachadas puras de re-export foram **fundidas de volta**:
  `Env`/`Subst`/`Unify` (4–6 linhas cada, só repassavam
  `Check_types`) e `semantic/types/check_literal` viraram parte
  de `compiler/semantic/core/check_types.ml`; a pasta
  `semantic/types/` foi removida. `Mir_order` fundiu-se em
  `Mir_analysis`.
- `.mli` pequeno não é problema quando a implementação é real e
  a interface é a fronteira pública (ex.: `lexer.mli`,
  `sha256.mli`). O problema é `.ml` pequeno que só repassa.
- Auditoria de micro-módulos por conteúdo: `Result_ext` removido
  (sem consumidor no compilador; só o próprio teste o mantinha
  vivo); `Check_driver_pure`/`Check_modules` fundidos no
  `Checker` — com uma ressalva: fundir **tudo** criou ciclo
  `Checker ↔ Check_exposure`, porque o módulo-folha existia para
  quebrá-lo. Os helpers foram então para as folhas corretas
  (`collect_defined_names` → `Check_resolve`, renderizadores de
  tipo → `Check_types`); `check_imports` fundiu-se em
  `Check_registration`. Pastas de módulo único (`core/`,
  `resolve/`, `modules/`, `types/`) foram achatadas/removidas:
  `semantic/` foi de 9 subpastas para 5.
- As fachadas `mir.ml`/`check.mli`/`cgen.mli` (só `include`s e
  re-exports `Mir.*`/`Check.*`/`Cgen.*`) foram **eliminadas**:
  os módulos apagados (`Mir`, `Check` como fachada, `Cgen` como
  fachada) não existem mais; cada consumidor referencia o módulo
  da passada/responsabilidade (`Mir_ssa`, `Check_traits`,
  `Cgen_decls`…). Os núcleos `Check` (inferência) e `Cgen`
  (cluster `gen_*`) permanecem como módulos reais, usando
  `open` internamente — nunca `include`.
