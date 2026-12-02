# Classes da família de modelos adaptáveis a desvio no heimdall

Referência **didática** de todas as classes dos modelos adaptáveis a desvio (`adp_retrain`,
`adp_recurrent` e suas peças), e de como se encaixam na hierarquia de detectores do heimdall. Estado:
heimdall **1.5.0** (pós-refatoração E1–E8 + E6). Para entender o `fit` como **linha de experimento**
(variabilidade, opcionalidade, derivação × instanciação), leia antes [`workflows.md`](workflows.md).

Todas as classes são S3 sobre `daltoolbox::dal_base()`, construídas pelo padrão
`class(obj) <- append("<classe>", class(obj))`. "Herança" abaixo significa essa cadeia de classes.

**Como ler este documento:** §1 mostra a composição do `adp_recurrent` (a linha completa); §2 a gestão de
conceitos; §3 a memória; §4 os dois modelos e a integração com os detectores; §5 as métricas; §6 traz a
tabela com **todas as classes** e seu papel; §7 os genéricos S3; §8 o histórico das decisões de design.

---

## 1. Visão geral — composição do `adp_recurrent`

```mermaid
classDiagram
    class adp_recurrent {
      +method : classifier
      +drift_method : drifter
      +model_manager : concept_pool
      +memory : memory_manager
      +check : slct_psi|NULL
      +trainer : model_trainer
      +rare_policy / record_policy / rank_check
      +act_concept : concept
      +fallback_concept : concept|NULL
      +fit(x, y)
      +predict(data, type)
    }
    class concept {
      <<classe S3 (new_concept)>>
      +model
      +memory : memory_manager
      +pipeline : trans_pipeline (one-hot + norm)
      +history / cache
      +th : threshold
      +uid / slot / qty / version
    }
    class concept_pool
    class selector
    class memory_manager
    class drifter
    class classifier {
      <<daltoolbox>>
    }

    adp_recurrent "1" o-- "1" concept_pool : model_manager
    adp_recurrent "1" o-- "1" drifter : drift_method
    adp_recurrent "1" o-- "1" memory_manager : memory (protótipo)
    adp_recurrent "1" o-- "1" classifier : method (protótipo)
    adp_recurrent "1" o-- "0..1" selector : check (slct_psi)
    adp_recurrent "1" *-- "1" concept : act_concept
    concept_pool "1" *-- "N" concept : concept_storage (slots)
    concept "1" *-- "1" memory_manager : janela de dados
    concept_pool "1" o-- "1" selector : model_selector + model_deleter
```

Fluxo em `fit()` (um lote rotulado): `remind_drift` (detector) → `remind_manage` (guardar/reusar/criar
conceito via concept_pool) → `remind_train` (treina o conceito ativo) → `remind_threshold` (limiar) →
atualiza a história do `check`. `predict()` responde com o conceito ativo ou, com `check`, com o
conceito escolhido só pelos atributos.

> **`concept` é uma classe S3** (E3), criada por `new_concept()` e projetada com `project()`. Carrega
> o modelo, a `pipeline` ajustada, a janela de memória, a história dos limites aprendidos, o limiar e
> metadados (`uid`, `slot`, `qty`, `version`).

---

## 2. Gestão de conceitos — `concept_pool` e `selector`

```mermaid
classDiagram
    class concept_pool {
      +model_selector : selector
      +model_deleter : selector
      +n_slots
      +concept_storage : list~concept~
      +history_order : before|after
      +history_init : none|blocks
      +add_concept(concept)
      +check_concept(X, y)
      +update_concept(concept, X, y, stage)
      +init_history(concept, block_size)
    }
    class concept_pool_inactive {
      +add_concept() : no-op
      +check_concept() : sem reuso
    }
    concept_pool <|-- concept_pool_inactive

    class selector {
      <<abstrata>>
      +select_model(concept_list, valid, X, y)
      +update_concept(concept, X, y, phase)
      +init_history(concept, block_size)
    }
    class slct_inactive
    class slct_psi {
      +max_psi / tol_quantile
      +numerical_cols / n_tiles
      +rank_by
    }
    class slct_ae {
      +ae_class / encoding_size
      +max_psi / tol_quantile
    }
    class slct_error_metrics {
      +tolerance / metric
      +init_blocks
    }
    class slct_psi_then_error {
      +psi : slct_psi
      +error : slct_error_metrics
      +pick
    }
    class slct_psi_then_best {
      +psi : slct_psi
      +among
    }
    class evictor {
      <<abstrata>>
      +evict(concept_list)
    }
    class evt_least_used
    class evt_redundant {
      +numerical_cols / n_tiles / min_qty
    }

    selector <|-- slct_inactive
    selector <|-- slct_psi
    selector <|-- slct_ae
    selector <|-- slct_error_metrics
    selector <|-- slct_psi_then_error
    selector <|-- slct_psi_then_best
    evictor <|-- evt_least_used
    evictor <|-- evt_redundant
    slct_psi_then_error *-- slct_psi
    slct_psi_then_error *-- slct_error_metrics
    slct_psi_then_best *-- slct_psi

    concept_pool o-- selector : model_selector
    concept_pool o-- evictor : model_deleter
```

**Dois papéis, dois contratos** (E4): não é mais um `selector` sobrecarregado.
- **`model_selector`** (classe `selector`) — escolhe, entre os conceitos guardados, um que sirva ao
  lote atual: `select_model()` devolve `list(cl, sc)`, com `sc = 0` quando nenhum serve → cria novo.
- **`model_deleter`** (classe `evictor`) — escolhe o slot a substituir quando todos estão ocupados:
  `evict()` devolve o índice do slot. Implementado por `evt_least_used` e `evt_redundant`.

**Limites aprendidos (compartilhados):** cada seletor compõe um **`learned_limit`** (`ac_selector.R`)
que encapsula o limite: fixo (ex. `slct_psi(max_psi=0.25)`) ou aprendido como o quantil
(`tol_quantile`) das estatísticas dos lotes que pertenceram ao conceito. Métodos `limit_record()`,
`limit_value()`, `limit_init()`, `limit_empty()`. As estatísticas por conceito ficam em
`concept$history[[key]]` — armazenamento compartilhado que o *pooling* entre conceitos exige.

---

## 3. Memória do conceito — `memory_manager`

```mermaid
classDiagram
    class memory_manager {
      +X : data.frame
      +y : data.frame
      +fit(X, y) : guarda janela
      +memory_balance(X, y) : dados de treino
    }
    class memory_basic {
      +memory_balance() : sem balanceamento
    }
    class memory_undersampling {
      +min_per_class
    }
    class memory_oversampling {
      +memory_balance() : SMOTE
    }
    memory_manager <|-- memory_basic
    memory_manager <|-- memory_undersampling
    memory_manager <|-- memory_oversampling
```

`fit()` guarda a janela de dados do conceito; `memory_balance()` devolve os dados de um treino cheio
(a partir do one-hot). Só as subclasses mudam o balanceamento: `basic` (nenhum),
`undersampling` (iguala classes por sorteio) e `oversampling` (SMOTE).

---

## 4. Modelos adaptáveis e integração com os detectores

```mermaid
classDiagram
    class drifter {
      <<abstrata>>
      +drifted : bool
      +fit(data)
      +update_state(value)
      +reset_state()
      +drifter_input(ctx) : default = lote inteiro
    }
    class error_based {
      +drifter_input(ctx) : resíduo prequencial
    }
    class dist_based {
      +target_feat
      +drifter_input(ctx) : resumo univariado
    }
    class mv_dist_based
    class multi_criteria
    class dummy {
      <<dfr_passive / dfr_inactive>>
    }
    drifter <|-- error_based
    drifter <|-- dist_based
    drifter <|-- mv_dist_based
    drifter <|-- multi_criteria
    drifter <|-- dummy

    class drift_workflow {
      <<abstrata>>
      +drift_method / warmup_size / verbose / drifted
    }
    class adp_retrain {
      +model / norm_model (normalizador, inclui nrm_memory online)
      +fit(x, y) / predict(data)
    }
    class adp_recurrent {
      +method / model_manager / preprocess ...
      +fit(x, y) / predict(data)
    }
    drift_workflow <|-- adp_retrain
    drift_workflow <|-- adp_recurrent
    drift_workflow ..> drifter : alimenta via drift_step() + drifter_input()
```

**Base comum (E5/E6):** `drift_workflow` é a família de workflows de adaptação a desvio — ancestral de
`adp_retrain` (modelo único, retraina no desvio; ex-`stealthy`) e `adp_recurrent` (repositório de
conceitos recorrentes; ex-`remind`). Detém o estado do processo (`drift_method`, `warmup_size`,
`verbose`, `drifted`) e o passo de drift **`drift_step()`** — que ambos usam para alimentar o detector e
resetá-lo no desvio. Cada subclasse é uma *linha de experimento* concreta (seu próprio backbone); ver
E6 em [refatoracao-model-manager.md](refatoracao-model-manager.md).

**`drifter_input(obj, ctx)`** (em `ac_drifter.R`) é a costura que escolhe o sinal monitorado por
família de detector, **sem `if (inherits(...))`**; `dummy` (passive/inactive) cai no default.

> **Por que o pré-processamento NÃO foi unificado nos dois:** o `adp_recurrent` guarda uma
> `trans_pipeline` ajustada e congelada por conceito; o `adp_retrain` suporta um normalizador **online**
> (`nrm_memory`, acumulado a cada lote), que não encaixa na `trans_pipeline` atual (que não re-ajusta no
> `transform`). É uma diferença legítima — unificar exigiria uma pipeline com normalizador online.

---

## 5. Métricas

| Função | Papel |
|---|---|
| `mt_fscore(f)` | Classe de métrica (`metric` do daltoolbox); `evaluate.mt_fscore` dá a F-beta de um lote **a partir das contagens**: `0` quando há positivos e o modelo erra tudo, `NA` só quando não há positivo algum. É o contrato que os seletores ERR/HYB precisam (penalizar, não pular); o antigo `mt_f1` foi fundido nela (ver §8/F3). |
| `cm_metrics()` | Accuracy/precision/recall/F1 a partir das contagens da matriz de confusão (vetorizado). |
| `f1_aggregate()` | F1 agregado (soma as matrizes de confusão de vários lotes e calcula o F1 uma vez; mesmo contrato de borda do `mt_fscore`). |

As demais métricas da família (`mt_accuracy`, `mt_precision`, `mt_recall`, `mt_rocauc`) estão em
`ac_metrics.R`.

---

## 6. Papel de cada classe (resumo)

| Classe | Arquivo | Papel |
|---|---|---|
| `drift_workflow` | `ac_drift_workflow.R` | Família de workflows de adaptação a desvio (base): estado comum (`drift_method`, `warmup_size`, `verbose`, `drifted`) e o passo `drift_step()`. |
| `adp_retrain` | `ac_stealthy.R` | Modelo único, retraina no desvio (ex-`stealthy`). |
| `adp_recurrent` | `ac_remind.R` | Classificador adaptável a desvio com gestão de conceitos (ex-`remind`). Orquestra detector, gestor, memória e treino, lote a lote. |
| `concept_pool` | `ac_manager.R` | Guarda conceitos em slots; no desvio, pede ao seletor um conceito que sirva. Decide quando/como a história dos limites é alimentada. |
| `concept_pool_inactive` | `ac_manager.R` | Nunca guarda nem reusa: todo desvio cria conceito novo (configurações de referência). |
| `selector` | `ac_selector.R` | Base dos seletores; `select_model()` escolhe o conceito a reusar. |
| `learned_limit` | `ac_selector.R` | Limite de aceitação (fixo ou quantil) que cada seletor compõe. |
| `slct_inactive` | `ac_selector.R` | Sempre reativa o conceito do slot 1. |
| `slct_psi` | `slct_psi.R` | Aceita conceito cujo PSI médio (atributos) está no limite; também usado pelo *check*. |
| `slct_ae` | `slct_ae.R` | PSI sobre o erro de reconstrução de um autoencoder por conceito. |
| `slct_error_metrics` | `slct_error_metrics.R` | Aceita conceito cujo erro no lote está dentro da tolerância do erro na própria memória. |
| `slct_psi_then_error` | `slct_psi_then_error.R` | Híbrido (HYB): estágio PSI e depois estágio de erro. Compõe `slct_psi` + `slct_error_metrics`. |
| `slct_psi_then_best` | `slct_psi_then_best.R` | PSI decide se o repositório cobre o lote; escolhe por maior F1 (PSI-best). |
| `evictor` | `ac_selector.R` | Base dos descartadores; `evict()` escolhe o slot a substituir. |
| `evt_least_used` | `slct_less_used.R` | *Evictor*: descarta o conceito menos usado. |
| `evt_redundant` | `slct_redundant.R` | *Evictor*: descarta o menos usado do par de conceitos mais parecidos (PSI). |
| `model_trainer` / `train_static` / `train_retrain` / `train_incremental` | `ac_trainer.R` | **Atividade de treino** (variação, escopo concept): como um conceito existente evolui. `advance_concept()`. |
| `rare_policy` / `rare_keep` / `rare_drop` | `ac_policy.R` | **Atividade opcional** (admissão de lote, escopo drift_workflow): o que fazer com lote raro. `rare_dropped()`. |
| `record_policy` / `rec_always` / `rec_stable` | `ac_policy.R` | **Atividade opcional** (registro no limite, escopo concept): quais lotes alimentam os limites. `record_limits()`. |
| `concept_ranker` / `rank_ratio` / `rank_psi` | `ac_selector.R` | **Variação** (escopo concept): critério do *check* para escolher conceito no predict. `rank_criterion()`. |
| `adapt_*` (`adapt_static`/`retrain`/`incremental`/`reset`) | `ac_reference.R` | **Referências — baselines** gerais de drift (derivações degeneradas sobre `concept_pool_inactive`). |
| `recurrent_incremental` / `recurrent_ensemble` | `ac_reference.R` | **Referências — método recorrente** (REMIND-I / REMIND-E), sobre `concept_pool`, defaults do artigo. |
| `memory_manager` | `ac_memory_manager.R` | Janela de dados do conceito + contrato de balanceamento. |
| `memory_basic` / `memory_undersampling` / `memory_oversampling` | idem / `memory_*.R` | Sem balanceamento / undersampling / SMOTE. |
| `mt_fscore` | `ac_metrics.R` | F-beta por contagens: `0` quando erra tudo havendo positivo, `NA` só sem positivo algum (contrato de seleção; `mt_f1` foi fundido nele). |
| `cm_metrics`, `f1_aggregate` | `metrics.R` | Métricas de F1 a partir de contagens (lote e agregado). |
| `drifter_input` (generic) | `ac_drifter.R` | Decide, por família de detector, o sinal monitorado; costura entre wrappers e detectores. |

---

## 7. Genéricos S3 e despacho

| Genérico | Definido por | Métodos |
|---|---|---|
| `fit`, `predict`, `transform`, `evaluate` | daltoolbox | `fit.adp_recurrent`, `fit.adp_retrain`, `predict.adp_recurrent`, `fit.memory_manager`, `evaluate.mt_fscore` |
| `drift_step` | heimdall | passo de drift compartilhado por `adp_retrain` e `adp_recurrent` |
| `advance_concept` | heimdall | `train_static`, `train_retrain`, `train_incremental` (atividade de treino) |
| `rare_dropped` | heimdall | `rare_keep`, `rare_drop` (admissão de lote) |
| `record_limits` | heimdall | `rec_always`, `rec_stable` (registro no limite) |
| `rank_criterion` | heimdall | `rank_ratio`, `rank_psi` (critério do check) |
| `select_model` | heimdall | `slct_inactive/psi/ae/error_metrics/psi_then_error/psi_then_best` |
| `evict` | heimdall | `evt_least_used`, `evt_redundant` |
| `project` | heimdall | `concept` |
| `add_concept`, `check_concept` | heimdall | `concept_pool`, `concept_pool_inactive` |
| `update_concept` | heimdall | `default`, `concept_pool`, `slct_psi/ae/error_metrics/psi_then_error/psi_then_best` |
| `init_history` | heimdall | `default`, `concept_pool`, `slct_psi/ae/error_metrics/psi_then_error/psi_then_best` |
| `memory_balance` | heimdall | `memory_manager`, `memory_undersampling`, `memory_oversampling` |
| `drifter_input` | heimdall | `drifter` (default), `error_based`, `dist_based` |

---

## 8. Pontos que podem guiar a refatoração (observações, não decisões)

- ~~**`concept` é uma `list` sem tipo.**~~ **Resolvido (E3):** virou classe S3 `new_concept()`, com
  `project()` como método. (`history`/`cache` seguem como campos; ver item dos limites abaixo.)
- ~~**`selector` com dois papéis**~~ **Resolvido (E4):** dois contratos — `select_model()` na base
  `selector` e `evict()` na nova base `evictor` (os `evt_*` migraram para ela). O `concept_pool` usa
  um `model_selector` (`selector`) e um `model_deleter` (`evictor`).
- ~~**Pré-processamento espalhado.**~~ **Resolvido (E1):** no `adp_recurrent` é uma `trans_pipeline`
  configurável (`one_hot()` + `zscore()` por default) ajustada por conceito; `project()` é o único
  ponto de projeção (modelo, detector, seletores). `caret` saiu dos Imports. O `adp_retrain` mantém o
  seu pré-processamento próprio **de propósito** (normalizador online `nrm_memory`; ver §4).
- ~~**`adp_retrain` × `adp_recurrent` (relação confusa).**~~ **Resolvido (E5/E6):** base comum
  `drift_workflow` (família de workflows de adaptação a desvio) + passo compartilhado `drift_step()`; a
  diferença é a gestão de conceitos (cada subclasse é uma linha de experimento com backbone próprio).
- ~~**Dependência não declarada:** `memory_oversampling` usa `smotefamily::SMOTE`.~~ **Resolvido (E2):**
  passou a usar `daltoolbox::bal_oversampling()` (SMOTE do próprio daltoolbox), sem dependência nova.
- ~~**Nome em português:** `f1_agregado`.~~ **Resolvido (E7/E8):** renomeado para `f1_aggregate` (sem
  alias — nomes antigos foram removidos de propósito).
- ~~**`mt_f1` × `mt_fscore`** (decisão D1).~~ **Resolvido (F3):** unificado numa só métrica, `mt_fscore`,
  reimplementada por contagens com o contrato de seleção (0 quando erra tudo havendo positivo; `NA` só sem
  positivo algum); `mt_f1` foi removido (fundido nela).
- ~~**Flags em string + `if/else`** (`training_mode`, `rare_batches`, `history_rule`, `check_rank`).~~
  **Resolvido (E6):** cada uma virou uma família de atividades plugável (`train_*`, `rare_*`, `rec_*`,
  `concept_ranker`), com elemento neutro onde cabe; o `fit` é uma linha de experimento (ver
  [`workflows.md`](workflows.md)). Referências (`adapt_*`, `recurrent_*`) como derivação + instanciação.
- ~~**lógica de limites aprendidos solta (`slct_history_*`).**~~ **Resolvido (E3):** encapsulada no
  componente **`learned_limit`** (fixo ou quantil) que cada seletor compõe; `history`/`cache` seguem
  como dicionários no conceito (o `history` precisa continuar lá para o *pooling* entre conceitos).
