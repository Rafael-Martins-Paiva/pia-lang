# ADR 0003 — Backend C99 único; async adiado até o IR semântico

Status: aceito; o item async foi supersedido pelo ADR 0004
   (pré-condições cumpridas: IR tipado + GC, modelo escolhido).

## Contexto

`#[effect: async|spawn]` é hoje apenas inferência declarativa:
não há runtime de concorrência, handlers de efeito, cancelamento
ou canais. O backend recebe AST/HIR e lê `Check.registry`
diretamente, sem MIR semântico completo nem source maps.

## Decisão

1. **C99 é o único backend** até o MIR ser semântico (lowering com
   tipos no nó, sem roundtrip HIR↔AST e sem a tabela de tipos por
   identidade física de `Check_types`). Antes disso, LLVM/Wasm
   só reimplementariam travessias sobre a AST.
2. **Async/spawn não ganha sintaxe nova** até haver: (a) IR
   tipado, (b) GC decidido (ADR 0002), (c) modelo escolhido entre
   handlers de efeito e concorrência estruturada + canais na
   stdlib. A escolha fica para o RFC de async.
3. **Zero dependências OCaml** permanece a política; verificação
   criptográfica de trust (assinaturas sobre o hash do `.piai`)
   exigirá ADR próprio vendorizando ou justificando dependência.

## Consequências

- O trabalho de linguagem no curto prazo é fundação (IR tipado,
  contexto de inferência único substituindo o núcleo recursivo de
  `check.ml` e o cluster `gen_*` de `cgen.ml`, compilação separada
  via `.piai` consumível) e não sintaxe.
- Features reservadas continuam explicitamente não implementadas
  em `docs/PROFILE.md`; keyword ou atributo existente não as
  promove a implementadas.
