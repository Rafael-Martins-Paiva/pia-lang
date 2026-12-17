# ADR 0005 — Profile estrito: default-deny opt-in por modo, não por sintaxe

Status: aceito (implementado junto com este ADR: `--strict`,
`--release` implica strict, `pia.toml [policy] strict = true`).

## Contexto

A crítica estrutural ao perfil verificado era consistente: caps,
efeitos, privilégios, trust e lockfile são todos **verificados quando
declarados**. Uma função/módulo sem `#[effect]`/`#[cap]`/`#[privileges]`
ou sem `[permissions]` roda com qualquer autoridade inferida — os
requisitos só aparecem no contrato. Isso contradiz a identidade
declarada do Pia ("seguro por construção", `checked when declared`
não basta para supply-chain).

Alternativas consideradas:

1. **Nova sintaxe** (`effect def`, capability como parâmetro tipado,
   `typeclass`/`instance`) — rejeitada: os mecanismos declarativos já
   existem e são mais expressivos (envelopes em três níveis,
   narrowing, grants de `pia.toml`); sintaxe nova criaria segundo
   modelo de autoridade coexistindo com o atual.
2. **Default-deny global imediato** — rejeitada como quebra total:
   todo o código existente (exemplos, stdlib, testes) foi escrito sob
   o perfil opt-in; exigir declaração universal de uma vez inviabiliza
   a migração.
3. **Profile estrito como modo nomeado** — escolhido: a verificação
   continua opt-in no modo padrão (dev), e vira default-deny quando o
   projeto/build pede (`--strict`, `--release`, ou `[policy] strict`
   no `pia.toml`). Um único interruptor para os cinco mecanismos.

## Decisão

**Strict mode** é efetivo quando qualquer uma destas fontes está
ligada: `--strict` na CLI, `--release` (release implica strict), ou
`strict = true` em `[policy]` do `pia.toml` descoberto a partir da
fonte. Efeitos em strict:

1. **Declaração obrigatória na fronteira exposta.**
   `Security_checks.check ~strict` falha com `E_STRICT_UNDECLARED`
   para toda função exposta (`func_exposed`) cujos caps/efeitos/
   privilégios **inferidos** sejam não-vazios e que não declare
   envelope em nenhum nível (`#[cap]`/`#[effect]`/`#[privileges]` na
   função ou no módulo — incluindo teto de privilégios de módulos
   ancestrais). Funções puras/sem autoridade não precisam declarar.
   Funções internas ficam cobertas transitivamente: o envelope
   declarado do wrapper exposto é conferido contra a inferência
   transitiva completa.
2. **Caller-check incondicional.** Caps/efeitos são conferidos em
   toda chamada (`caps_checked`/`effects_checked` sempre verdadeiros
   em strict). Para função interna sem declaração, o conjunto
   permitido é a sua própria inferência transitiva (plumbing interno
   compila); para função declarada, é o envelope declarado — que é
   onde o check morde.
3. **Contratos exigem assinatura verificável.** `load_config
   ~require_signed` em strict: `.piai` sem assinatura, com assinatura
   nula, ou assinado sem trust roots configuradas para verificá-lo é
   `E_TRUST_UNSIGNED_CONTRACT`. Fora de strict, o comportamento atual
   é mantido (assinatura ignorada sem roots, por compatibilidade).
4. **Lockfile obrigatório quando há projeto.** Com `pia.toml`
   descoberto, `verify_project` já exigia `pia.lock` em todo modo;
   em strict isso permanece e o lock verificado cobre também o
   fechamento transitivo de dependências (ver `PACKAGES.md`).
   Builds single-file sem `pia.toml` continuam válidos (sem deps
   externas não há o que pinar).
5. **Cache key inclui strict.** O fingerprint de build passou a
   incluir `strict=%b` ao lado de `release=%b`, para nunca servir
   artefato entre modos.

## Consequências

- `pia build --release examples/hello.pia` agora falha com
  `E_STRICT_UNDECLARED` até o exemplo declarar envelope — quebra
  intencional e documentada de `--release`, com migração mecânica:
  declarar `#[cap]`/`#[effect]`/`#[privileges]` no módulo ou na
  função exposta.
- A stdlib declara envelopes de módulo (`#[privileges]` nos módulos
  `std_*` donos das primitivas gated), então programas strict que
  só usam stdlib continuam compilando quando o código do usuário
  declara o seu envelope.
- O modo padrão permanece opt-in para não quebrar o desenvolvimento
  interativo; a recomendação é `strict = true` no `pia.toml` de
  qualquer projeto publicado ou consumido como dependência.
- Não resolvido por este ADR (registrado para trabalho futuro):
  enforcement em runtime de bounds sobre valores dinâmicos,
  regra de órfãos para impls (ADR 0006), rotação de chaves além de
  revogação, e assinatura do binário final.
