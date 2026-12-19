# Exemplos pendentes (features ainda não implementadas)

Cada arquivo `.pia` desta pasta é um **sketch comentado** da
sintaxe/comportamento desejados para uma feature ainda não
existente na linguagem — o código está inteiramente comentado
porque não compila hoje. O cabeçalho de cada arquivo diz o que
falta, onde está rastreado em `docs/APLICACOES_REAIS.md` e qual é
o substituto atual mais próximo. (`mergesort.pia` é a exceção:
código executável hoje, mostrando que o algoritmo cabe em Pia
atual; o `sort` da stdlib permanece insertion sort.)

| Arquivo | Feature pendente |
| --- | --- |
| `char_type.pia` | Tipo `char` e literais de caractere |
| `thread_pool.pia` | Pool de threads limitado |
| `cancel_finally.pia` | Cancelamento atravessando `finally`/`errdefer` |
| `tenant_ifc.pia` | `TenantId` tipado e IFC multi-rótulo |
| `pion_git.pia` | Fontes git/registry no `pion` |
| `strict_default.pia` | `--strict` como perfil default |
| `editor_debugger.pia` | `codeAction` no LSP e DAP (debugger) |
| `mergesort.pia` | (executável) mergesort escrito em Pia hoje |
