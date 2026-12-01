# Classes do REMIND (model manager) no heimdall

Mapa das classes incorporadas do REMIND e de como elas se encaixam na hierarquia de detectores do
heimdall. Objetivo: servir de base para análise e refatoração de orientação a objetos. É um retrato
do **estado atual** (heimdall 1.5.0, commit `d566413`), não uma proposta.

Todas as classes são S3 sobre `daltoolbox::dal_base()` e são construídas pelo padrão
`class(obj) <- append("<classe>", class(obj))`. "Herança" abaixo significa essa cadeia de classes.

---

## 1. Visão geral — composição do `remind`

```mermaid
classDiagram
    class remind {
      +method : classifier
      +drift_method : drifter
      +model_manager : manager
      +memory : memory_manager
      +check : slct_psi|NULL
      +training_mode : static|retrain|incremental
      +act_concept : concept
      +fallback_concept : concept|NULL
      +fit(x, y)
      +predict(data, type)
    }
    class concept {
      <<list, não é classe S3>>
      +model
      +memory : memory_manager
      +oh_model (one-hot)
      +norm_model
      +history / cache
      +th : threshold
      +uid / slot / qty / version
    }
    class manager
    class selector
    class memory_manager
    class drifter
    class classifier {
      <<daltoolbox>>
    }

    remind "1" o-- "1" manager : model_manager
    remind "1" o-- "1" drifter : drift_method
    remind "1" o-- "1" memory_manager : memory (protótipo)
    remind "1" o-- "1" classifier : method (protótipo)
    remind "1" o-- "0..1" selector : check (slct_psi)
    remind "1" *-- "1" concept : act_concept
    manager "1" *-- "N" concept : concept_storage (slots)
    concept "1" *-- "1" memory_manager : janela de dados
    manager "1" o-- "1" selector : model_selector + model_deleter
```

Fluxo em `fit()` (um lote rotulado): `remind_drift` (detector) → `remind_manage` (guardar/reusar/criar
conceito via manager) → `remind_train` (treina o conceito ativo) → `remind_threshold` (limiar) →
atualiza a história do `check`. `predict()` responde com o conceito ativo ou, com `check`, com o
conceito escolhido só pelos atributos.

> **`concept` não é uma classe** — é uma `list` criada por `remind_concept()`. Carrega modelo,
> pré-processadores (one-hot + normalização), a janela de memória, a história dos limites aprendidos,
> o limiar e metadados (`uid`, `slot`, `qty`, `version`). É o principal candidato a virar uma classe
> própria numa refatoração.

---

## 2. Gestão de conceitos — `manager` e `selector`

```mermaid
classDiagram
    class manager {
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
    class manager_inactive {
      +add_concept() : no-op
      +check_concept() : sem reuso
    }
    manager <|-- manager_inactive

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
    class slct_less_used
    class slct_redundant {
      +numerical_cols / n_tiles / min_qty
    }

    selector <|-- slct_inactive
    selector <|-- slct_psi
    selector <|-- slct_ae
    selector <|-- slct_error_metrics
    selector <|-- slct_psi_then_error
    selector <|-- slct_psi_then_best
    selector <|-- slct_less_used
    selector <|-- slct_redundant
    slct_psi_then_error *-- slct_psi
    slct_psi_then_error *-- slct_error_metrics
    slct_psi_then_best *-- slct_psi

    manager o-- selector : usa em 2 papéis
```

**Dois papéis do `selector`** (mesma classe base, contratos diferentes de `select_model()`):
- **`model_selector`** — escolhe, entre os conceitos guardados, um que sirva ao lote atual
  (`select_model` devolve `list(cl, sc)`, com `sc = 0` quando nenhum serve → cria conceito novo).
- **`model_deleter`** — escolhe o slot a substituir quando todos estão ocupados
  (`select_model` devolve o índice do slot). Usado por `slct_less_used` e `slct_redundant`.

**Limites aprendidos (compartilhados):** `slct_history_add()` / `slct_history_limit()` em
`ac_selector.R` guardam, por conceito, a estatística dos lotes que lhe pertenceram e devolvem o
limite como quantil (`tol_quantile`) — a menos que o limite seja fixo (ex. `slct_psi(max_psi=0.25)`).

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

## 4. Integração com os detectores — `drifter`, `drifter_input` e `stealthy`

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

    class stealthy {
      +model / drift_method / norm_model
      +fit(x, y) / predict(data)
    }
    remind ..> drifter : alimenta via drifter_input()
    stealthy ..> drifter : alimenta via drifter_input()
```

**`drifter_input(obj, ctx)`** (generic novo, em `ac_drifter.R`) é a costura que `remind` e `stealthy`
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
| `remind` | `ac_remind.R` | Classificador adaptável a desvio com gestão de conceitos. Orquestra detector, gestor, memória e treino, lote a lote. |
| `manager` | `ac_manager.R` | Guarda conceitos em slots; no desvio, pede ao seletor um conceito que sirva. Decide quando/como a história dos limites é alimentada. |
| `manager_inactive` | `ac_manager.R` | Nunca guarda nem reusa: todo desvio cria conceito novo (configurações de referência). |
| `selector` | `ac_selector.R` | Base dos seletores; `select_model()` nos papéis de *selector* e *deleter*; infraestrutura dos limites aprendidos. |
| `slct_inactive` | `ac_selector.R` | Sempre reativa o conceito do slot 1. |
| `slct_psi` | `slct_psi.R` | Aceita conceito cujo PSI médio (atributos) está no limite; também usado pelo *check*. |
| `slct_ae` | `slct_ae.R` | PSI sobre o erro de reconstrução de um autoencoder por conceito. |
| `slct_error_metrics` | `slct_error_metrics.R` | Aceita conceito cujo erro no lote está dentro da tolerância do erro na própria memória. |
| `slct_psi_then_error` | `slct_psi_then_error.R` | Híbrido (HYB): estágio PSI e depois estágio de erro. Compõe `slct_psi` + `slct_error_metrics`. |
| `slct_psi_then_best` | `slct_psi_then_best.R` | PSI decide se o repositório cobre o lote; escolhe por maior F1 (PSI-best). |
| `slct_less_used` | `slct_less_used.R` | *Deleter*: descarta o conceito menos usado. |
| `slct_redundant` | `slct_redundant.R` | *Deleter*: descarta o menos usado do par de conceitos mais parecidos (PSI). |
| `memory_manager` | `ac_memory_manager.R` | Janela de dados do conceito + contrato de balanceamento. |
| `memory_basic` / `memory_undersampling` / `memory_oversampling` | idem / `memory_*.R` | Sem balanceamento / undersampling / SMOTE. |
| `mt_f1`, `cm_metrics`, `f1_aggregate` | `metrics.R` | Métricas de F1 (`f1_agregado` = alias depreciado). |
| `drifter_input` (generic) | `ac_drifter.R` | Decide, por família de detector, o sinal monitorado; costura entre wrappers e detectores. |

---

## 7. Genéricos S3 e despacho

| Genérico | Definido por | Métodos |
|---|---|---|
| `fit`, `predict`, `transform`, `evaluate` | daltoolbox | `fit.remind`, `predict.remind`, `fit.memory_manager`, `evaluate.mt_f1` |
| `select_model` | REMIND | 8 seletores (`slct_*`) |
| `add_concept`, `check_concept` | REMIND | `manager`, `manager_inactive` |
| `update_concept` | REMIND | `default`, `manager`, `slct_psi/ae/error_metrics/psi_then_error/psi_then_best` |
| `init_history` | REMIND | `default`, `manager`, `slct_psi/ae/error_metrics/psi_then_error/psi_then_best` |
| `memory_balance` | REMIND | `memory_manager`, `memory_undersampling`, `memory_oversampling` |
| `drifter_input` | heimdall | `drifter` (default), `error_based`, `dist_based` |

---

## 8. Pontos que podem guiar a refatoração (observações, não decisões)

- **`concept` é uma `list` sem tipo.** É a estrutura mais central e manipulada por quase todas as
  classes (manager, selectors, remind). Promovê-la a classe S3 com construtor/acessadores
  encapsularia `version`, `history`, `cache`, `th` e os pré-processadores.
- **`selector` com dois papéis** (`model_selector` × `model_deleter`) sobrecarrega `select_model()`
  com duas assinaturas e dois tipos de retorno. Separar em dois genéricos (ou duas classes base)
  deixaria o contrato explícito.
- **Pré-processamento espalhado.** `remind_preprocess()` (one-hot + normalização) vive no `remind`,
  mas `slct_psi_then_best` e `slct_ae` também chamam `remind_preprocess()` — acoplamento do seletor ao
  interno do remind. O `stealthy` tem `.stealthy_project_batch()` com o mesmo papel: candidato a um
  componente de projeção compartilhado.
- ~~**Dependência não declarada:** `memory_oversampling` usa `smotefamily::SMOTE`.~~ **Resolvido:** passou
  a usar `daltoolbox::bal_oversampling()` (SMOTE do próprio daltoolbox), sem dependência nova.
- ~~**Nome em português:** `f1_agregado`.~~ **Resolvido:** renomeado para `f1_aggregate`, com
  `f1_agregado` como alias depreciado.
- **`mt_f1` × `mt_fscore`:** o heimdall já tem `mt_fscore`; avaliar se `mt_f1` deve coexistir ou ser
  substituído (decisão D1).
- **`history`/`cache` genéricos no conceito** são dicionários por chave de seletor; parte da lógica de
  limites aprendidos (`slct_history_*`) está solta em `ac_selector.R` em vez de encapsulada.
