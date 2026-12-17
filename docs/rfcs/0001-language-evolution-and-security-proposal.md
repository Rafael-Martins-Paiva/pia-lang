# RFC 0001 — Proposta profissional de evolução da linguagem e segurança para Pia

**Status:** Proposta técnica / Revisão arquitetural  
**Escopo:** Avaliação crítica e matriz de priorização para futuras extensões de Pia  
**Alinhamento:** Módulos fechados, capacidades (`#[cap]`), efeitos (`#[effect]`), privilégios granulares (`#[privileges]`), IFC tipado (`Secret[T]`), ownership linear (`#[linear]`), e contratos determinísticos `.piai`.

---

## 1. Contexto e Princípio Diretriz

Pia adota o princípio de C e de linguagens orientadas a sistemas seguros: **o núcleo é mecanismo; comportamento de domínio e políticas robustas são expressos por construções estaticamente verificáveis**. 

Qualquer proposta de nova funcionalidade sintática ou semântica deve passar pelo crivo rigoroso do manifesto de Pia:
1. **Intencionalmente segura por padrão:** não depender de convenções de projeto.
2. **Sem autoridade ambiente:** visibilidade e privilégios precisam ser explícitos e verificados.
3. **Fronteira inquebrável:** nada atravessa módulos ou pacotes sem contrato exposto (`#[expose]` e `.piai`).
4. **Complexidade controlada:** evitar a sobreposição simultânea de múltiplos modelos teóricos complexos (ex.: ownership completo + borrow checking + lifetimes + effect handlers + tipos dependentes).

O compilador atual (implementado em OCaml, com backend C99 e GC conservador) já valida um subconjunto avançado: módulos fechados, inferência transitiva de caps/efeitos, privilégios com parâmetros limitados, trust com assinaturas Ed25519, IFC tipado mínimo com rótulos `Secret[T]`, tipos sink opacos, ownership linear mínimo (`#[linear]`), borrow lexical e lifetimes tipados.

---

## 2. Avaliação Crítica das Propostas de Expansão

Abaixo está a análise técnica de cada proposta conceitual levantada para Pia, dividida entre o que deve ser adotado, o que deve ser adaptado e o que deve ser rejeitado.

### 2.1. Tipos Refinados vs. Tipos Opacos com Construtores Seguros
* **Proposta:** Sintaxe inline como `path: str where starts_with(path, "public/")`.
* **Avaliação Crítica:** Embora elegantes, tipos refinados arbitrários exigem um solver de restrições (SMT ou similar) no compilador para soundness estático, elevando monumentalmente a complexidade do typechecker.
* **Decisão em Pia:** Rejeitar a sintaxe inline arbitrária. Pia utiliza o modelo robusto de **tipos opacos (`opaque`) e construtores seguros (smart constructors)**. Exemplos reais já implementados na stdlib: `FilePathSafe` (via `confine`), `UrlTrusted` (via `trust_url`), `SafeHtml` (via `escape_html`). Isso garante segurança de domínio sem complexidade de solver.

### 2.2. Máquinas de Estado e Recursos Lineares (Typestate)
* **Proposta:** `File[Opened] -> File[Closed]` para impedir reuso de recursos.
* **Avaliação Crítica:** Typestate completo em nível de tipo exige polimorfismo de estado ou affine types sofisticados. No entanto, Pia já implementa rastreamento flow-sensitive com `#[linear]`, regiões `borrow` e referências com lifetime (`&'a mut T`).
* **Decisão em Pia:** Priorizar **escopos de recurso gerenciados com garantia de fechamento** (evoluindo `with` ou `errdefer`/`finally`) em vez de polimorfismo de estado complexo. O uso de tipos marcados com `#[linear]` associados a handles opacos já previne o esquecimento ou duplo uso de tokens e conexões em nível de variável.

### 2.3. Contratos Executáveis (`require` e `ensure`)
* **Proposta:** Pré-condições e pós-condições declaradas nas funções:
  ```pia
  require x > 0
  ensure result >= 0
  ```
* **Avaliação Crítica:** 
  * `require` (pré-condição) como assertion simples confunde validação de entrada não confiável (que deve retornar `result[T, E]`) com invariantes de contrato interno.
  * `ensure` (pós-condição) é extremamente valioso para garantir que o resultado de uma função satisfaz invariantes antes do retorno.
* **Decisão em Pia:** Adotar `ensure` como pós-condição opcional de função, verificada em todos os caminhos de `return`. O bloco de pós-condição pode inspecionar o valor de retorno (`result`). Pré-condições de entrada continuam a ser tratadas por tipagem, `option`/`result` e guardas de `match`.

### 2.4. Políticas de Dados e IFC (Information Flow Control)
* **Proposta:** Impedir implicitamente o uso de dados sensíveis em sumidouros públicos (ex.: `deny secret if public_sink`).
* **Avaliação Crítica:** A verificação estática de IFC (`Secret[T]`, `Untrusted[T]`, `TenantScoped[T]`) combinada com a rejeição de fluxos para `std_io.print` (`E_SECRET_PUBLIC`) e desclassificação explícita (`declassify`) **já está implementada**.
* **Decisão em Pia:** Rejeitar novas keywords de política (`deny`). Consolidar e expandir o lattice de IFC existente na stdlib, garantindo que novos sinks adotem os tipos opacos protegidos.

### 2.5. Testes e Propriedade Integrados à Linguagem (`#[property]`)
* **Proposta:** Testes de propriedade com asserções embutidas via `#[property]`.
* **Avaliação Crítica:** Embora desejado, test-frameworks de propriedade exigem geradores de valores arbitrários (quickcheck) e estratégias de shrinking que pertencem ao toolchain e à biblioteca de teste, não à gramática central do compilador.
* **Decisão em Pia:** Manter o modelo atual (`pia test` descobrindo arquivos `*_test.pia` com asserções normais e snapshots `--snapshot`), expandindo bibliotecas de suporte a teste em Pia puro na stdlib, sem inflar o parser com atributos de teste proprietários.

### 2.6. Verificabilidade por Exemplo e Contratos de API
* **Proposta:** Snapshots de APIs, geradores de documentação e rastreamento de contratos.
* **Avaliação Crítica:** Totalmente alinhado com a filosofia de Pia. O compilador já gera contratos deterministicamente em JSON (`.piai`) com assinaturas Ed25519, e o comando `pia doc` gera documentação Markdown a partir do código e comentários.
* **Decisão em Pia:** Priorizar a evolução do toolchain para **comparação de contratos (`pia contract --check`)** e detecção estática de quebras de ABI/API entre versões de pacotes via diff de `.piai`.

---

## 3. Síntese: O que Evitar e O que Priorizar

### O que Pia DEVE EVITAR explicitamente:
1. **Herança e classes mutáveis:** Conflita com registros imutáveis por padrão, enums e pattern matching.
2. **Macros irrestritas (procedural macros):** Destroem a previsibilidade do typechecker, do contrato `.piai` e do analisis estático de segurança.
3. **Exceções sem tipos ou sem escopo:** O modelo atual (`raise` e `try/case` estático, com `finally` e `errdefer`) é o limite seguro.
4. **Complexidade cumulativa de ownership:** Adotar borrow checking completo com lifetimes arbitrários e lifetimes de referência em toda estrutura aninhada tornaria a linguagem impenetrável; o perfil atual (`#[linear]` + borrow regional + lifetimes acotados) atinge o equilíbrio ótimo para sistemas seguros sem virar Rust.

### A Ordem Correta de Evolução (Roadmap Pragmático):
1. **Fronteira e Consistência (Curto Prazo):**
   - Consolidar o profile estrito (`--strict` / `pia.toml [policy] strict = true`), que torna obrigatória a declaração de envelopes de segurança (ADR 0005) e proíbe impls órfãos (ADR 0006).
   - Introduzir checagem de compatibilidade de contratos `.piai` no gerenciador de pacotes (`pion verify`).
2. **Confiabilidade Interna (Médio Prazo):**
   - Introduzir pós-condições (`ensure`) para funções, garantindo invariantes de saída.
   - Refinar o gerenciamento de recursos com escopos determinísticos de limpeza.
3. **Tooling Avançado (Longo Prazo):**
   - Evoluir o LSP e o formatador (`pia fmt`).
   - Geradores de teste baseados em contratos.
