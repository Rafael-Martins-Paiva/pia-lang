# ADR 0004 — Async/spawn: concorrência estruturada cooperativa

Status: aceito (fatia mínima implementada junto com este ADR).

## Contexto

O ADR 0003 adiou async/spawn até haver (a) IR tipado, (b) GC
decidido e (c) escolha de modelo. As três condições foram
cumpridas: o IR tipado (Hir/MIR) é a base do pipeline, o GC
conservador do ADR 0002 está em produção (raízes de globais,
frames de exceção e scan da stack principal), e `async`/`spawn`
já existem como nomes reservados de caps/efeitos.

Restava escolher o modelo. Alternativas consideradas:

1. **Handlers de efeito** — exigiriam runtime CPS/continuations e
   redesign das exceções resumíveis; incompatível com o codegen
   C direto atual e com o GC conservador por scan de stack.
2. **Threads do SO (pthreads)** — o GC atual só escaneia a stack
   principal; cada thread precisaria de raízes próprias
   registradas, e o cadeado de exceção (`setjmp` global) é
   por-processo. Exige auditoria de thread-safety antes de uso.
3. **Green threads (ucontext)** — pilhas alternativas quebram o
   scan conservador da stack e a interação com frames `setjmp`.

## Decisão

**Concorrência estruturada cooperativa** como primeiro modelo:

- `spawn(thunk: () -> unit) -> int` enfileira a closure e devolve
  um id monotônico de tarefa. A closure não executa no spawn.
- `block_on(id: int) -> unit` executa, na thread principal e em
  ordem FIFO, todas as tarefas pendentes até o id (inclusive).
  Id desconhecido ou já concluído é erro de runtime.
- Tarefas podem chamar `spawn`/`block_on` reentrantemente
  (a tarefa é marcada concluída antes de executar).
- Sem resultado por canal nesta fatia: resultados fluem por
  células capturadas (`let mut`) existentes; sem cancelamento,
  timeout ou preempção.
- `spawn`/`block_on` inferem cap+efeito `spawn` (como as
  primitivas privilegiadas), então funções `#[effect(pure)]` que
  os chamam são rejeitadas pela verificação de efeitos existente
  quando ativa. Thunks genéricos e retornos não-unit são
  rejeitados no checker (`E_ASYNC`).

## Consequências

- Determinístico e testável; zero risco novo ao GC.
- Futures com valores e escopos estruturados implementados na
  fatia seguinte: `spawn_value(thunk) -> future[T]`, `await(f)`
  (idempotente, roda pendentes até o id) e `spawn_scope:` (join de
  todas as filhas na saída; futuros criados no escopo exigem
  `await` por nome antes da saída; `return` dentro do escopo é
  rejeitado). Canais cooperativos implementados na fatia
  seguinte: `channel[T]()`, `send(ch, v)` (não-bloqueante, fila
  ilimitada) e `recv(ch) -> option[T]` (`None` se vazio; o
  produtor só roda via await/block_on/saída de escopo). Açúcar
  `async def` e blocking recv ficam para fatias seguintes.
- Paralelismo real só depois de auditoria de thread-safety do GC
  (raízes por thread) e do cadeado de exceções.
