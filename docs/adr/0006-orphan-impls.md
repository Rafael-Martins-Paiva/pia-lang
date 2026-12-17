# ADR 0006 — Impls órfãos: permitidos no modo padrão, rejeitados em strict

Status: aceito (implementado junto com este ADR em modo strict).

## Contexto

O Pia não tinha regra de órfão: qualquer módulo podia implementar um
trait importado para um tipo importado. A coerência global
(`E_TRAIT_IMPL_DUPLICATE`, inclusive contra contratos carregados)
impede duas impls do mesmo par trait/alvo, mas não impede que uma
dependência seja a **única** provedora de um impl para o trait de
outra dependência sobre o tipo de uma terceira — mudando a semântica
de dispatch que o consumidor observa, sem que nenhum dos dois
módulos "donos" tenha aprovado o impl.

Para a identidade de supply-chain do Pia, proveniência importa: um
impl deve ser descobrível no contrato do módulo que define o trait
ou o tipo-alvo. Alternativas:

1. **Proibir órfãos sempre** — rejeitada como quebra ampla: testes e
   código cross-module legítimos (ex.: impl em `main` para
   `trait` de biblioteca sobre record local) dependem disso; e há
   casos em que nenhum dos dois lados pode escrever o impl sem ciclo
   de import (trait em A, tipo em B, A não pode importar B).
2. **Permitir sempre, só com coerência** — status quo: rejeitada para
   strict, porque o consumidor em modo estrito aceita de bandeja um
   impl cuja origem não aparece em nenhum contrato que ele pinou.
3. **Permitir no modo padrão, rejeitar em strict** — escolhida, no
   mesmo espírito do ADR 0005: o modo padrão preserva compatibilidade;
   o profile estrito é onde a garantia de proveniência é vendida.

## Decisão

Em strict mode (`--strict`/`--release`/`[policy] strict`), a expansão
de impls (`Checker.expand_trait_impls ~strict`, chamado pelo loader
com o modo efetivo) rejeita com `E_TRAIT_ORPHAN` todo impl cujo
módulo implementador não é nem o módulo definidor do trait
(componente-módulo do nome qualificado do trait) nem o módulo
definidor do tipo-alvo (`type_module` em `registry.types` para
alvos `TNamed`; alvos builtin — `int`, `list[T]`, tuplas — não têm
módulo definidor, então só o trait salva). Fora de strict, nada
muda.

Consequências:

- Impls reconstruídos de `.piai` são atribuídos ao módulo sintético
  do contrato, que também define o trait reconstruído — passam.
- Mover um impl órfão para o tipo ou o trait pode criar ciclo de
  import em grafos já existentes; nesses casos o projeto deve ficar
  fora de strict ou quebrar o ciclo extraindo o trait (recomendado).
- A visibilidade em contrato não muda: impls de traits expostos já
  viajam no `.piai` do módulo do trait; impls órfãos em modo padrão
  continuam visíveis apenas no módulo que os define — limitação
  aceita e documentada, coberta em strict pela rejeição.

## Nota: símbolos FFI nativos

Relacionado: a camada `extern def`/`ffi.native` (ADR implícito no
`PROFILE.md` §FFI) resolve símbolos no linker do `cc`. Esses símbolos
não entram no `pia.lock` (a árvore hasheada é `.pia`/`.piai`) nem
têm allowlist configurável. Decisão registrada: enquanto não houver
registry de pacotes com código nativo, `extern` permanece confinado
a módulos com `#[privileges(ffi.native)]` declarados e chamadas sob
`with unsafe: Unsafe:`; qualquer dependência que declare esse
privilégio aparece nos grants validados pelo lockfile, que é hoje o
ponto de auditoria. Uma allowlist de símbolos por projeto é trabalho
futuro, não bloqueante para o profile strict atual.
