# Classes da família de modelos adaptáveis a desvio (ex-REMIND) no heimdall

Mapa das classes incorporadas do REMIND e de como elas se encaixam na hierarquia de detectores do
heimdall. Objetivo: servir de base para análise e refatoração de orientação a objetos. É um retrato
do **estado atual** (heimdall 1.5.0, commit `d566413`), não uma proposta.

Todas as classes são S3 sobre `daltoolbox::dal_base()` e são construídas pelo padrão
`class(obj) <- append("<classe>", class(obj))`. "Herança" abaixo significa essa cadeia de classes.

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
      +training_mode : static|retrain|incremental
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

## 4. Integração com os detectores — `drifter`, `drifter_input` e `adp_retrain`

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

    class adp_retrain {
      +model / drift_method / norm_model
      +fit(x, y) / predict(data)
    }
    adp_recurrent ..> drifter : alimenta via drifter_input()
    adp_retrain ..> drifter : alimenta via drifter_input()
```

**`drifter_input(obj, ctx)`** (generic novo, em `ac_drifter.R`) é a costura que `adp_recurrent` e `adp_retrain`
usam para alimentar qualquer detector **sem `if (inherits(...))`**. Cada família implementa o seu
método; `dummy` (passive/inactive) cai no default da classe base e é alimentado como os demais — o
que fez o `dfr_passive` voltar a sinalizar desvio sob o REMIND no heimdall 1.4.0+.

---

## 5. Métricas

| Função | Papel |
|---|---|
| `mt_f1()` | Classe de métrica (`metric` do daltoolbox); `evaluate.mt_f1` dá o F1 de um lote. É o que os seletores ERR/HYB usam. |
| `cm_metrics()` | Accuracy/precision/recall/F1 a partir das contagens da matriz de confusão (vetorizado). |
| `f1_aggregate()` | F1 agregado (soma as matrizes de confusão de vários lotes e calcula o F1 uma vez). `f1_agregado()` segue como alias depreciado. |

---

## 6. Papel de cada classe (resumo)

| Classe | Arquivo | Papel |
|---|---|---|
| `adp_recurrent` | `ac_remind.R` | Classificador adaptável a desvio com gestão de conceitos. Orquestra detector, gestor, memória e treino, lote a lote. |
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
| `memory_manager` | `ac_memory_manager.R` | Janela de dados do conceito + contrato de balanceamento. |
| `memory_basic` / `memory_undersampling` / `memory_oversampling` | idem / `memory_*.R` | Sem balanceamento / undersampling / SMOTE. |
| `mt_f1`, `cm_metrics`, `f1_aggregate` | `metrics.R` | Métricas de F1 (`f1_agregado` = alias depreciado). |
| `drifter_input` (generic) | `ac_drifter.R` | Decide, por família de detector, o sinal monitorado; costura entre wrappers e detectores. |

---

## 7. Genéricos S3 e despacho

| Genérico | Definido por | Métodos |
|---|---|---|
| `fit`, `predict`, `transform`, `evaluate` | daltoolbox | `fit.adp_recurrent`, `predict.adp_recurrent`, `fit.memory_manager`, `evaluate.mt_f1` |
| `select_model` | REMIND | `slct_inactive/psi/ae/error_metrics/psi_then_error/psi_then_best` |
| `evict` | REMIND | `evt_least_used`, `evt_redundant` |
| `project` | REMIND | `concept` |
| `add_concept`, `check_concept` | REMIND | `concept_pool`, `concept_pool_inactive` |
| `update_concept` | REMIND | `default`, `concept_pool`, `slct_psi/ae/error_metrics/psi_then_error/psi_then_best` |
| `init_history` | REMIND | `default`, `concept_pool`, `slct_psi/ae/error_metrics/psi_then_error/psi_then_best` |
| `memory_balance` | REMIND | `memory_manager`, `memory_undersampling`, `memory_oversampling` |
| `drifter_input` | heimdall | `drifter` (default), `error_based`, `dist_based` |

---

## 8. Pontos que podem guiar a refatoração (observações, não decisões)

- ~~**`concept` é uma `list` sem tipo.**~~ **Resolvido (E3):** virou classe S3 `new_concept()`, com
  `project()` como método. (`history`/`cache` seguem como campos; ver item dos limites abaixo.)
- ~~**`selector` com dois papéis**~~ **Resolvido (E4):** dois contratos — `select_model()` na base
  `selector` e `evict()` na nova base `evictor` (os `evt_*` migraram para ela). O `concept_pool` usa
  um `model_selector` (`selector`) e um `model_deleter` (`evictor`).
- ~~**Pré-processamento espalhado.**~~ **Resolvido (E1):** agora é uma `trans_pipeline` configurável
  (`one_hot()` + `zscore()` por default) guardada ajustada no conceito; `project_concept()` é o único
  ponto de projeção, usado por modelo, detector e seletores. `caret` saiu dos Imports. *(texto antigo
  abaixo, para referência.)* `remind_preprocess()` (one-hot + normalização) vivia no `adp_recurrent`,
  mas `slct_psi_then_best` e `slct_ae` também chamavam `remind_preprocess()` — acoplamento do seletor ao
  interno do adp_recurrent. O `adp_retrain` tem `.stealthy_project_batch()` com o mesmo papel: candidato a um
  componente de projeção compartilhado.
- ~~**Dependência não declarada:** `memory_oversampling` usa `smotefamily::SMOTE`.~~ **Resolvido:** passou
  a usar `daltoolbox::bal_oversampling()` (SMOTE do próprio daltoolbox), sem dependência nova.
- ~~**Nome em português:** `f1_agregado`.~~ **Resolvido:** renomeado para `f1_aggregate`, com
  `f1_agregado` como alias depreciado.
- **`mt_f1` × `mt_fscore`:** o heimdall já tem `mt_fscore`; avaliar se `mt_f1` deve coexistir ou ser
  substituído (decisão D1).
- ~~**lógica de limites aprendidos solta (`slct_history_*`).**~~ **Resolvido (E3):** encapsulada no
  componente **`learned_limit`** (fixo ou quantil) que cada seletor compõe; `history`/`cache` seguem
  como dicionários no conceito (o `history` precisa continuar lá para o *pooling* entre conceitos).
