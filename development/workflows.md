# Workflows de adaptação a desvio como linhas de experimento

Este documento descreve como os modelos adaptáveis a desvio do heimdall — `adp_retrain` (linha simples,
ex-`stealthy`) e `adp_recurrent` (linha com gestão de conceitos recorrentes, ex-`remind`) — são
**linhas de experimento** no sentido de Marinho et al. (*Deriving scientific workflows from algebraic
experiment lines*, FGCS 68:111–127, 2017). Serve de mapa conceitual para **entender e estender** os dois
modelos. O mapa de classes está em [`classes.md`](classes.md); o histórico, em [`historico.md`](historico.md).

## 1. O vocabulário (AEL aplicado ao `fit`)

O `fit()` de um modelo adaptável é um **workflow**: uma sequência fixa de **atividades**, cada uma
consumindo o estado (modelo/conceito + lote + estatísticas) e produzindo o estado atualizado. Sobre esse
workflow, a AEL dá quatro conceitos:

- **Atividade** — uma etapa do `fit` (detectar, treinar, …). É um objeto com um método; o "schema" de uma
  atividade é o que ela lê e escreve no estado.
- **Variabilidade (ponto de variação + variantes)** — uma atividade com mais de uma *abordagem*; a
  **derivação** escolhe exatamente uma variante. Ex.: *treinar* → `train_static` / `train_retrain` /
  `train_incremental`.
- **Opcionalidade (incluir/suprimir + elemento neutro)** — uma atividade que pode ser suprimida; suprimir
  = deixar o estado passar inalterado (**preservação de schema**). O caso "não faz nada" é uma **classe
  neutra**, não um `if`. Ex.: *descartar lote raro* → `rare_drop` (inclui) × `rare_keep` (neutro).
- **Derivação × instanciação** — *derivar* é escolher as abordagens (quais variantes, quais opcionais);
  *instanciar* é ligar a parâmetros concretos (`max_psi`, `n_slots`, `train_size`, …). Um **método de
  referência** é uma linha derivada que se instancia com parâmetros.
- **Regras de composição** — restrições entre escolhas (ex.: `history_order="after"` exige
  `history_init="blocks"`), validadas na montagem da linha.

**Base comum:** `drift_workflow` é a família dos workflows de adaptação a desvio. Detém o estado do
processo (`drift_method`, `warmup_size`, `verbose`, `drifted`) e o passo de drift compartilhado
`drift_step()`. `adp_retrain` e `adp_recurrent` são **duas linhas concretas** (backbones próprios) dessa
família.

```
drift_workflow  (família; drift_step())
├── adp_retrain     — linha simples: um modelo, retreina no desvio
└── adp_recurrent   — linha com conceitos recorrentes (gestão de conceitos)
```

---

## 2. Linha simples — `adp_retrain` (ex-`stealthy`)

Um **único modelo** que é retreinado quando o detector acusa desvio. Não há conceitos nem reuso.

### Backbone do `fit`

```
projetar lote ──▶ detectar (drift_step) ──▶ [se desvio] descartar modelo + reset
                                        └──▶ acumular janela ──▶ (re)treinar quando houver dados
```

### Atividades e o que varia

| Atividade | Papel | Variabilidade / opcionalidade |
|---|---|---|
| projeção | normaliza o lote (normalizador online `nrm_memory`) | parâmetro `norm_class` (instanciação) |
| detectar | `drift_step()` alimenta o `drift_method` e reseta no desvio | **variação**: qualquer `dfr_*` |
| resposta ao desvio | descarta o modelo obsoleto e retreina | parâmetros `obsolete_model`, `class_balance`, `active_warmup`, `incremental_memory` |
| limiar | decisão por `th` | parâmetro `th` |

A variabilidade da linha simples é pequena: essencialmente **qual detector** monitora o erro. É a linha
certa quando não se espera recorrência de regimes — só manter um modelo em dia.

### Observação de design

`adp_retrain` mantém o seu **normalizador online** (`nrm_memory`, que acumula a cada lote) em vez da
`trans_pipeline` do `adp_recurrent` — uma diferença legítima (a pipeline atual não re-ajusta no
`transform`). Modelar `nrm_memory` como atividade de normalização online é o que permitiria, no futuro,
`adp_retrain` colapsar numa derivação de `adp_recurrent` (ver E6-(ii) em
[`refatoracao-model-manager.md`](refatoracao-model-manager.md)).

---

## 3. Linha com conceitos recorrentes — `adp_recurrent` (ex-`remind`)

Mantém um **repositório de conceitos** e os **reusa** quando um regime visto antes retorna. É a linha
completa, com todos os pontos de variação e opcionalidade.

### Backbone do `fit` (atividades obrigatórias, ordem fixa)

```
admissão do lote ──▶ detectar ──▶ gerir conceitos ──▶ treinar ──▶ limiar ──▶ registrar
   (rare_policy)      (drift_step)   (concept_pool)     (trainer)             (record_policy)
```

E no `predict`, opcionalmente, o **check** escolhe o conceito que responde a partir só das features.

### Pontos de variação (escolher uma variante)

| Ponto | Base | Variantes | Era a flag |
|---|---|---|---|
| treinar | `model_trainer` | `train_static` (neutro de "atualizar modelo"), `train_retrain`, `train_incremental(epochs)` | `training_mode` |
| gerir | — | `concept_pool` (guarda/reusa) × `concept_pool_inactive` (nunca reusa) | — |
| selecionar conceito | `selector` | `slct_psi`, `slct_ae`, `slct_error_metrics`, `slct_psi_then_error`, `slct_psi_then_best`, `slct_inactive` | — |
| descartar conceito (pool cheio) | `evictor` | `evt_least_used`, `evt_redundant` | — |
| detectar | — | qualquer `dfr_*` | — |
| ranquear no check | `concept_ranker` | `rank_ratio`, `rank_psi` (sem neutro: ambos são critérios reais) | `check_rank` |

### Atividades opcionais (incluir × suprimir; o neutro deixa passar)

| Atividade | Incluir | Neutro (suprimir) | Era a flag |
|---|---|---|---|
| admissão de lote raro | `rare_drop` (descarta <1% positivos) | `rare_keep` | `rare_batches` |
| registro no limite aprendido | `rec_stable` (não registra em desvio real) | `rec_always` | `history_rule` |
| check no predict | `slct_psi(...)` | `NULL` | `check` |
| passos do pré-processamento | `one_hot()`, `zscore()`, … | pipeline sem o passo (identidade) | — |

### Regras de composição (validadas na montagem)

- `history_order="after"` ⇒ `history_init="blocks"` (no `concept_pool`).
- `history_init="blocks"` ⇒ `train_size ≥ 2 × tamanho do lote` (verificada no 1º treino, pois o lote só é
  conhecido em tempo de execução).
- `train_incremental(epochs)` ⇒ `epochs ≥ 1` (no próprio construtor).
- `check` deve ser `NULL` ou um `slct_psi()`.

### O `concept`

A peça reusada é o `concept` (classe S3, `new_concept()`): guarda o `model`, a `pipeline` de
pré-processamento ajustada, a janela de dados (`memory`), o limiar `th`, os limites aprendidos
(`history`) e o estado dos seletores (`cache`). Projeta-se um lote no espaço do modelo com `project()`.

---

## 4. Derivação + instanciação: os métodos de referência

Uma **referência** é uma linha **derivada** (abordagens fixadas) que se **instancia** com parâmetros.
Os construtores de referência vivem em [`ac_reference.R`](../R/ac_reference.R):

- **Baselines gerais (`adapt_*`)** — derivações degeneradas sobre `concept_pool_inactive` (um modelo, sem
  reuso), que mostram que `adp_recurrent` generaliza os baselines clássicos de concept drift:
  - `adapt_static` — treina uma vez e congela.
  - `adapt_retrain` — retreina do zero a cada lote.
  - `adapt_incremental(epochs)` — atualização incremental (online learning).
  - `adapt_reset(detector)` — detecta e reinicia (modelo novo a cada desvio).
- **Método recorrente (`recurrent_*`)** — sobre `concept_pool`, com os defaults do artigo:
  - `recurrent_incremental` — REMIND-I (treino incremental do conceito ativo).
  - `recurrent_ensemble` — REMIND-E (conceitos congelados, reuso em ensemble).

Exemplo (derivação `recurrent_incremental` + instanciação por parâmetros):

```r
model <- recurrent_incremental(
  method = cla_nb("target", c("FALSE", "TRUE")),  # instanciação
  train_size = 250, numerical_cols = c("x1", "x2"),
  n_slots = 20, n_tiles = 5, tol_quantile = 0.8, epochs = 5
)
```

A derivação fixa *quais* atividades (treino incremental, pool PSI + `evt_least_used`, `rare_drop`,
`rec_always`); os *valores* ficam como argumentos. Um exemplo executável está em
[`notebooks/examples/3_concept_management/recurrent_concepts.Rmd`](../notebooks/examples/3_concept_management/recurrent_concepts.Rmd).

---

## 5. Como crescer uma alternativa (a fronteira fixo × classe nova)

A regra que evita o arrependimento:

> **O backbone (a ordem das atividades) é fixo.** O que varia *dentro* dele é atividade; o que muda *a
> forma* dele é classe.

- **Abordagem nova num ponto de variação** (um novo `train_*`, um novo `slct_*`, um novo `rank_*`) =
  **uma classe-variante nova**, plugada na camada certa — nunca um modelo novo, nunca toca no backbone.
- **Atividade opcional nova** (preservando schema) = adicionar à linha como opcional, com seu neutro.
- **`adp_recurrent_alternative` só se justifica** quando muda o **backbone** — uma atividade nova na
  espinha obrigatória, ou uma ordem/dependência diferente. Aí é outra *linha*, não outra derivação.

**Escopo e nome:** o nome de uma atividade segue a **abstração de que ela depende**, não a classe que
hoje a usa — escopo `drift_workflow` (ex.: admissão de lote, detector) ou escopo `concept` (treino,
seletor, evictor, limite, ranker). Prefixo atrelado a `adp_recurrent` fica reservado ao caso em que uma
atividade precise ler um campo *privado* dele — o que seria sinal de vazamento do backbone, a corrigir.

**Evolução documentada (E6-(ii)):** um contrato de atividade **uniforme** para todo o backbone (cada
etapa um objeto com schema explícito) e uma **identidade única `state → state`** reutilizável por qualquer
ponto opcional (hoje cada família tem seu próprio neutro). Detalhe em
[`refatoracao-model-manager.md`](refatoracao-model-manager.md).
