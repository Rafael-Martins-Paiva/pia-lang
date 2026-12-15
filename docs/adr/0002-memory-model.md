# ADR 0002 — Modelo de memória: GC sobre `PValue`

Status: implementado em variante conservadora (ver nota ao final).

## Contexto

O runtime retém toda alocação até o fim do processo
(`docs/PROFILE.md`, seção Backend C99): sem `free`, sem GC,
`errdefer`/`finally` não reclamam memória, e a suíte sanitizer roda
com `detect_leaks=0`. Programas longos vazam por construção.

## Decisão

Alvo: **coletor de lixo preciso/varredura-mark sobre os valores
`PValue`**, com raízes nas células compartilhadas de closures,
frames de exceção `setjmp` e variáveis de módulo. Não adotar
ownership/borrow-checking (exigiria sintaxe e checker novos,
incompatível com closures mutáveis compartilhadas e com o
perfil atual) nem arenas escopadas como modelo único (exige
anotação de lifetime na linguagem).

## Nota de implementação

O coletor shipped é conservador (não preciso): marca a partir das
raízes de globais de módulo registradas pelo código gerado, da
cadeia de frames de exceção e de um scan da stack C, resolvendo
ponteiros interiores por faixa de endereço e sem precisar de
informação de tipos — adequado à representação `PValue` por valor.
Um handler `atexit` libera todos os blocos restantes na saída do
processo (é o que permite `detect_leaks=1` no CI). Dividir
`pia_runtime.c` por subsistema resta como organização interna.

## Consequências

- A decisão é pré-requisito de async/concorrência: nenhuma sintaxe
  de concorrência entra antes do GC responder por células
  capturadas que sobrevivem ao frame.
- O runtime C foi dividido por subsistema junto com o GC:
  `pia_runtime_gc.c` (alocador/GC), `pia_runtime_dict.c`
  (dicionários), `pia_runtime_values.c` (valores/clone/aritmética),
  `pia_runtime_strings.c` (strings/render/conversões) e
  `pia_runtime.c` (núcleo: falhas, primitivas gated, print, raise),
  com helpers compartilhados em `pia_runtime_internal.h`; build,
  `scripts/verify.sh` e CI compilam/lincam os cinco arquivos.
- `detect_leaks=1` ativo no CI desde que o GC + handler de exit
  entraram; o gate `-Wall -Wextra -Werror -pedantic` vale para o
  runtime e todo C gerado.
