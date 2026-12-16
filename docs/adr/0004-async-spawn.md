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
  `async def` implementado na fatia seguinte (desugar para
  wrapper `future[T]` + `spawn_value` sobre corpo privado).
  Recv bloqueante integrado ao scheduler na fatia seguinte:
  `recv_blocking(ch) -> option[T]` espera em condvar no modo
  paralelo e drena tarefas pendentes no cooperativo (deadlock
  sem tarefas pendentes é erro fatal); `close(ch)` acorda todos
  os receptores e `send` em canal fechado falha. `block_on`
  tornou-se idempotente como `await` para paridade entre modos.
- Paralelismo real só depois de auditoria de thread-safety do GC
  (raízes por thread) e do cadeado de exceções.

## Adendo — paralelismo real (auditoria de GC/exceções)

Auditoria prévia à execução em threads:

- **GC**: registry global sem lock, coleta disparada por qualquer
  thread em `pia_xmalloc`, e scan conservador apenas da stack da
  thread principal (`pia_gc_stack_bottom` único). Coletar com
  workers vivos perderia referências só em stacks de workers.
- **Exceções**: `pia_exn_top` global — um `raise`/`longjmp` de uma
  thread pularia para o frame de outra (UB). `pia_fail` chama
  `exit()`, que rodaria o handler `atexit` do GC com threads vivas.

Decisões implementadas:

1. Registry/freelist do GC sob um mutex global; coleta é
   **suprimida enquanto houver workers ativos** (`pia_gc_workers_active`),
   retomando após os joins — sem coletor concorrente nem scans
   parciais. Alocações durante a fase paralela só crescem.
2. `pia_exn_top` virou `_Thread_local`: cada thread tem sua cadeia
   de handlers; `raise` sem handler na thread é erro fatal do
   processo (como na principal).
3. `spawn`/`spawn_value` sobem threads reais por padrão
   (`-pthread`, joined por `await`/`block_on`/saída de escopo);
   `PIA_COOPERATIVE=1` restaura a execução cooperativa em FIFO da
   fatia original. Auto-await (`pia_current_task`) é detectado.
4. Tabela de tarefas e canais são protegidos por mutexes próprios
   (ordem de locks: tarefa/canal → GC; nunca o inverso).

Resta como risco documentado: escritas concorrentes às mesmas
células capturadas são corridas do programa (não do runtime);
`exit()` por erro fatal com workers vivos pode correr com o
handler de saída do GC — programas devem juntar via escopo/await.

## Adendo 2 — coleta stop-the-world com safepoints

A supressão de coleta com workers ativos (adendo anterior) fazia
a memória crescer sem limite durante fases paralelas longas. A
coleta agora é **stop-the-world**, só na thread principal:

- threads registram suas ranges de stack (`pia_gc_register_worker`,
  via `pthread_getattr_np`) e flusham registradores via `setjmp`
  ao estacionar;
- com um pedido de coleta, workers estacionam em safepoints
  (entrada de `pia_xmalloc`/`pia_xrealloc`); joins e condvars
  marcam o slot como `blocked` (stacks estáticas escaneáveis);
  o registry opera sob o mutex do GC com marcação `blocked`
  durante os locks;
- o coletor espera todos os workers estacionados/bloqueados,
  escaneia raízes + stacks/registradores dos workers, varre e
  retoma. Worker sem alocação pode atrasar a coleta (limitação
  documentada); erro fatal com workers vivos segue terminando o
  processo.

## Adendo 3 — cancelamento cooperativo

`cancel(id|future)` marca a tarefa; o unwind acontece no próximo
safepoint de alocação da própria tarefa (threads via `longjmp`
para o trampolim da tarefa; tarefas cooperativas enfileiradas
são marcadas concluídas sem executar). `await` em tarefa
cancelada é erro fatal de runtime; `block_on` em cancelada é
sucesso (join idempotente). Não há preempção: tarefa sem
alocações não observa o cancelamento até o próximo safepoint.

## Adendo 4 — select sobre canais/futuros

`select:` com cases `v = recv(ch)`, `v = await(f)` e `default:`
(escolhe o primeiro case pronto em ordem de declaração). Sem
`default`, o select bloqueia: no modo paralelo espera por
condvar/checagem de conclusão; no cooperativo drena tarefas
pendentes (deadlock sem pendentes é erro fatal). Com `default`,
nada pronto no instante vira o ramo default (semântica
não-bloqueante à la Rust). Exprs de case devem ser variáveis
canal/futuro (restrição da fatia).

## Adendo 5 — coleta incremental (heap) + pausa final curta

A coleta stop-the-world completa foi refinada: a marcação do
grafo heap avança em fatias limitadas (256 itens) nos safepoints
(alocação, back-edges, entradas de função) enquanto mutadores
rodam, com blocos novos nascendo marcados-não-escaneados. A
pausa final continua parando o mundo apenas para ressemear de
raízes/stacks (autoritativo, sem depender de barreiras de
escrita) e varrer o restante não-escaneado — o custo da pausa é
proporcional ao volume não processado incrementalmente, não ao
heap inteiro. Coleta concorrente sem nenhuma pausa segue fora
de escopo (exigiria barreiras em toda escrita gerada).

## Adendo 6 — barreiras de escrita e pausa final só de raízes/stacks

O adendo 5 mantinha uma pausa final autoritativa (ressemeada de
todas as raízes/stacks) porque blocos já escaneados podiam ganhar
referências a blocos antigos não marcados depois da varredura —
o buraco preto→branco, que a ressemeada só cobria parcialmente.
Agora toda escrita heap→ponteiro passa por barreira
(`pia_gc_write_barrier`): stores de células do código gerado,
setters `pia_field_set`/`pia_index_set`/`pia_set_deref`,
construtores que preenchem arrays de itens, captures de closure,
fila de canal e arrays de dicionários. As faixas sujas são
registradas sob um mutex próprio e curto (mutadores com locks de
tarefa/canal nunca esperam o lock do GC) e sombreadas nos chunks
incrementais. A pausa final fica curta de verdade: semeia apenas
raízes/stacks/registradores, aplica as barreiras pendentes e
drena blocos marcados não escaneados antes de varrer. Coleta
concorrente sem pausa alguma continua fora de escopo.

## Adendo 7 — cancelamento preemptivo via SIGURG

`cancel` passou a preemptar workers paralelos com SIGURG
(handler instalado uma única vez via `pthread_once`): o handler
desenrola direto para o trampolim `setjmp` da tarefa, cobrindo
loops apertados e chamadas FFI longas que nunca passam por um
safepoint. Para nunca desenrolar segurando lock, cada thread
mantém uma profundidade de seção crítica (TLS) incrementada em
torno das regiões com mutex do runtime (tarefas, canais, GC,
park, barreiras) e dos `malloc`/`realloc`; nessas regiões o
handler retorna e o próximo safepoint é o backstop. Um sinal
entregue antes de a thread instalar o trampolim é perdido, mas
a flag `cancelled` é rechecada logo após o `setjmp` na entrada
da thread. Comportamento inalterado no modo cooperativo (tarefas
enfileiradas são marcadas done sem rodar).

## Adendo 8 — snapshot no início, término concorrente com quarentena

A pausa final stop-the-world (adendos 5–6) foi removida: o único
momento STW do ciclo é o snapshot no início da marcação, quando
workers estacionam/bloqueiam e raízes, stacks registradas e
dumps de registradores são semeados. A partir daí a marcação é
incremental (barreiras de escrita do adendo 6) e o término não
estaciona ninguém: drena barreiras/fila, reordena o registro e
decide por quarentena — bloco não marcado ganha `dead=1` e só é
liberado no ciclo seguinte se continuar inalcançável do snapshot
daquele ciclo e nunca tiver sido guardado via barreira (o que o
ressuscitaria). Como nenhuma referência nova pode apontar para um
bloco morto sem passar por alocação (nasce marcado), snapshot
inicial ou barreira, liberar mortos de um ciclo inteiro é seguro
com mutadores rodando. Workers que nunca alcançam safepoint
atrasam o snapshot inicial (mesma limitação de antes); o custo é
um ciclo de retenção extra do lixo.

## Adendo 9 — snapshot sem pausa por captura via sinal

O snapshot stop-the-world do início do ciclo (adendo 8) foi
substituído por captura assistida por sinal: o coletor envia
SIGUSR2 a cada worker registrado; o handler descarrega os
registradores interrompidos no slot do worker (sigsetjmp) e
sinaliza conclusão, retomando a execução imediatamente. Com
registradores capturados e stacks semeadas durante a execução
(valores lidos de stacks são conservativos — qualquer palavra
lida era um ponteiro válido no momento da leitura, e arestas do
heap seguem cobertas por marcação incremental + barreiras), um
ciclo inteiro de coleta roda sem estacionar mutador algum —
inclusive workers girando em FFI sem safepoints, que antes
travavam o snapshot. Resta como janela aceita: um worker pode
terminar entre o envio do sinal e a leitura da sua stack (a
varredura então lê memória de stack cacheada/reciclada, apenas
conservativa), e workers registrados após o início do snapshot
dependem de alocação marcada-ao-nascer + barreiras.

## Adendo 10 — snapshot deliberado: lista fixa e gerações por slot

As duas janelas residuais do adendo 9 foram fechadas por
construção. (1) A lista de workers do snapshot é copiada sob
`pia_gc_park_lock` no início da captura: quem registra depois
fica deterministicamente fora daquele ciclo (dependendo de
alocação marcada-ao-nascer, barreiras e marcação a partir de
raízes já semeadas — como um worker recém-criado, cujas
referências iniciais fluem do thunk na tabela de tarefas
raizada ou da stack do criador). (2) Cada slot carrega uma
geração incrementada a cada registro: a captura sinaliza os
`pthread_t` da lista e a espera/cada leitura de stack e
registradores confere a geração — um slot reutilizado por um
novo worker nunca é escaneado com a range do anterior, e uma
captura atrasada de um `pthread_t` morto/reciclado é ignorada
pela divergência de geração. Resta apenas a leitura conservativa
de stacks de workers ainda vivos durante a semeadura (valores
são marcados pelo que valiam no instante da leitura).
