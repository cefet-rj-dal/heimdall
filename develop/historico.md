# Histórico — heimdall

Relato cronológico do que já foi feito. O que falta fica em `development/planejamento.md`; o
contexto para retomar, em `development/nextprompt.md`. Mapa de classes: `development/classes.md`.
Detalhe do desenho da refatoração do model manager: `development/refatoracao-model-manager.md`.

Duas trilhas correram em paralelo sobre a `main` e foram consolidadas aqui:
- **A) Preparação CRAN + documentação** (detectores, notebooks, empacotamento).
- **B) Incorporação do REMIND + refatoração do model manager** (versão 1.5.0).

---

## Trilha A — Preparação CRAN e documentação

### 2026-12-01 — Diagnóstico inicial (CRAN)
- Auditoria do repositório/empacotamento: testes `testthat` verdes; `man/*.Rd` com `\examples` e
  `\value` (exceto o dataset `st_drift_examples`), sem `\dontrun{}`; `daltoolboxdp` (Suggests) no CRAN.
- Bloqueios identificados e tratados nas fases seguintes: `Rplots.pdf` versionado, `notebooks/` fora do
  `.Rbuildignore`, URL 404 em `dfr_dde`, 3 exemplos de `eikmeans` > 5 s.
- Criados `development/planejamento.md` e `development/historico.md` (inspirados em `pydaltoolbox/develop/`).

### 2026-12-01 — Fase 1 (bloqueios imediatos do CRAN)
- `.Rbuildignore` + `.gitignore` ajustados; `Rplots.pdf` removido da raiz; tarball limpo validado.
- `dfr_dde`: `\url{}` do repo privado (404) → `\code{...}`.
- `eikmeans`/`eikmeans_test`/`dfr_eikmeans`: amostras dos exemplos reduzidas (de ~9–11 s para < 0.35 s)
  preservando a detecção; `tools::checkRd()` 0 problemas; `test-dde.R`/`test-eikmeans.R` verdes.

### 2026-12-01 — Fase 2 (reorganização `notebooks/` + `conversor.R`)
- Removidos 30 `.docx` legados (`examples/*/doc/`); `conversor.R` corrigido (`readme.r` case-insensitive).
- Referências `Rmd/`→`notebooks/` atualizadas no CI, `.gitattributes`, `CONTRIBUTING.md`, README,
  `examples/Readme.md` e scripts de teste. `git grep` confirmou 0 referências remanescentes.

### 2026-12-01 — Fase 3 (exemplos dos 18 novos detectores)
- Criados 18 notebooks em `1_detection/` + 13 em `2_online_prediction/`; renderizados via `conversor.R`
  com 0 `## Error`; 31/31 scripts `.R` verdes em execução isolada.
- README, `_pkgdown.yml` e vignettes revisados para os 33 drifters.
- *Nota:* reexecutar `conversor.R` completo no dev container regenera também `dfr_aedd` (backend Python).

---

## Trilha B — Incorporação do REMIND e refatoração (1.5.0)

### 2026-12-01 — Incorporação do REMIND (commit `7c3d693`, v1.5.0)
- Os 14 fontes do pacote `remind` (de `msc-rodrigo/R/`) copiados para `heimdall/R/`; `@import heimdall`
  removido; NAMESPACE+man/ regenerados (roxygen2 8.1.1) sem churn. Exemplo mínimo (`cla_nb`) roda
  idêntico ao fonte original (incorporação fiel).
- Apagados os branches remotos obsoletos: `model_manager`, `detec_cooldown`, `soccer_drifts`, `update`
  (restam `main` e `gh-pages`). Rodrigo Machado adicionado como autor.

### 2026-12-01 — Refino OO do `drifter_input` (commit `d566413`)
- Generic `drifter_input()` em `ac_drifter.R` (métodos error_based/dist_based/default): removeu a cadeia
  de `if (inherits(...))` em `remind_drift` e no `fit.stealthy`, e o caso especial `dummy`.
  `dfr_passive`/`dfr_inactive` caem no default e são alimentados (REMIND volta a adaptar sob `dfr_passive`).

### 2026-12-01 — Refatoração do model manager (E1–E8)
Plano e desenho em `development/refatoracao-model-manager.md`; mapa em `classes.md`.
- **E8/E2** (`872d19b`): `f1_agregado`→`f1_aggregate`; `memory_oversampling` via `daltoolbox::bal_oversampling`
  (remove `smotefamily`).
- **E7** (`133708f`): renomeação de famílias — `remind`→`adp_recurrent`, `stealthy`→`adp_retrain`,
  `manager`/`manager_inactive`→`concept_pool`/`concept_pool_inactive`,
  `slct_less_used`/`slct_redundant`→`evt_least_used`/`evt_redundant`.
- **Aliases removidos** (`eea1f54`): a pedido do autor, nomes antigos quebram (proposital). Rename
  propagado em todo o repo (mensagens, descrições, vignettes, README, notebooks, exemplos);
  `test-stealthy.R`→`test-adp_retrain.R`. Mantidas só notas "(formerly named …)".
- **E1** (`9bf7de0`): pré-processamento vira `trans_pipeline` configurável; novos `one_hot()` e
  `trans_pipeline()`; `project()` único ponto de projeção; `caret` removido dos Imports.
- **E3** (`2f7d491`): `concept` vira classe S3 (`new_concept()`, `project()`); `learned_limit` encapsula
  os limites aprendidos (`limit_record/value/init/empty`).
- **E4** (`a5f9f0e`): separa `select_model()` (base `selector`) de `evict()` (nova base `evictor`);
  `evt_least_used`/`evt_redundant` migram para `evictor`.
- **E5** (`bc5df34`): base comum dos dois modelos adaptáveis + passo de drift compartilhado.
- Validação de cada fase: `load_all`, e2e `adp_recurrent` idêntico, `test-adp_retrain` 54/54,
  `test-validation` 20/20.

### 2026-12-02 — E6-(i): o `fit` como linha de experimento (AEL)
Modelado sobre o formalismo de Algebraic Experiment Line (Marinho et al., FGCS 68:111–127, 2017).
Cada passo validado como **comportamento idêntico** (comparação new × old via `git stash`, com cenários
exercitando os dois ramos de cada flag) e pushado.
- **Base `adaptive_model → drift_workflow`** (`31252e5`): a família de workflows de adaptação a desvio;
  `adaptive_detect → drift_step`; `ac_adaptive.R → ac_drift_workflow.R`. Liberta `concept` (escopo concept).
- **`training_mode → train_*`** (`c995a7d`): `ac_trainer.R` — `model_trainer` + `train_static()` (neutro)
  / `train_retrain()` / `train_incremental(epochs)`; generic `advance_concept()`. O 1º treino de um
  conceito novo é backbone; a evolução delega ao trainer. `epochs_incremental` migrou para
  `train_incremental`. `slct_ae` usa `inherits(trainer,"train_incremental")`; callback `trainer → fit_block`.
- **`rare_batches`/`history_rule` → atividades opcionais** (`b…`; `ac_policy.R`): admissão de lote
  (`rare_keep` neutro / `rare_drop`; `rare_dropped()`) e registro de limite (`rec_always` neutro /
  `rec_stable`; `record_limits()`).
- **`check_rank → concept_ranker`** (em `ac_selector.R`): `rank_ratio()` / `rank_psi()`; `rank_criterion()`.
- **Regras de composição** (`de9bd6b`): já estavam no lugar (validações no construtor; a inter-atividade
  `history_order="after" → history_init="blocks"` no `concept_pool`). Formalizada `train_incremental → epochs ≥ 1`.
- **Referências = derivação + instanciação** (`7c51afe`; `ac_reference.R`): baselines `adapt_*`
  (`adapt_static/retrain/incremental/reset`, sobre `concept_pool_inactive`) e método recorrente
  `recurrent_incremental` (REMIND-I) / `recurrent_ensemble` (REMIND-E), com os defaults do artigo.
  Smoke test: os 6 montam e rodam, comportamentos distintos.
- Princípio de escopo/nomenclatura: o nome segue a abstração (`drift_workflow`/`concept`), nunca a classe
  `adp_recurrent`; prefixo de contexto reservado a vazamento de estado.

### 2026-12-02 — F1: `NEWS.md` 1.5.0 e coerência da documentação
- Criada a seção **`# heimdall 1.5.0`** no `NEWS.md`: incorporação do REMIND (model manager), o único
  breaking change real para o usuário (`stealthy()`→`adp_retrain()`, sem alias), a API de atividades do
  `adp_recurrent` (train_*/rare_*/rec_*/concept_ranker e demais classes como *new features*, pois chegaram
  agora), os construtores de referência `adapt_*`/`recurrent_*` e a saída de `smotefamily` dos Imports.
- Verificada a **coerência dos docs executáveis** com a API nova por varredura estática: nenhum símbolo
  removido/renomeado (`stealthy`, `remind`, `manager`, `slct_less_used/redundant`, `training_mode`,
  `rare_batches`, `history_rule`, `check_rank`, `adaptive_model`) aparece em `notebooks/`, `examples/`,
  `vignettes/` ou `README`. Os `norm_class` encontrados são do `adp_retrain` (parâmetro que ele mantém),
  não do antigo `adp_recurrent`. O re-render completo via `conversor.R` (precisa do backend Python p/
  `dfr_aedd`) fica para a validação no dev container (F4).

### 2026-12-02 — F2: exemplo do model manager
- Criado `notebooks/examples/3_concept_management/recurrent_concepts.Rmd`: compara `recurrent_incremental()`
  (REMIND-I) com o baseline `adapt_incremental()` num stream com regime recorrente `A→B→A`, evidenciando o
  **reuso de conceitos** (o id do conceito do regime A reaparece quando A volta: `NA NA NA 1 2 2 2 1 1`;
  o baseline mantém só o conceito `1`). Usa `cla_nb` (sem torch/Python) para render leve.
- Registrada a pasta `3_concept_management/` na seção "Folder structure" do índice
  `notebooks/examples/Readme.Rmd`.
- Código validado via `load_all` (executa e mostra o reuso). Render para `.md` (e do índice) fica para a
  F4 (conversor completo com o pacote 1.5.0 instalado).

### 2026-12-02 — F4: validação CRAN local (até antes da submissão)
- `R CMD check --as-cran` (Windows, R 4.5.0): 1º run **0 erros, 1 warning, 5 notes**; 2º run (pós-correções)
  **0/0/1**, e a única NOTE era o `check_run.log` (artefato do próprio run). Confirmado por `R CMD build`
  que o tarball **não inclui** `check_run.log` nem `cran-comments.md` → check limpo **0/0/0** (resta só a
  NOTE padrão de submissão que o CRAN adiciona).
- Correções: documentados os genéricos `add_concept`/`check_concept`/`memory_balance` (WARNING);
  `@importFrom graphics hist`; chaves escapadas em `adp_recurrent` (`\{...\}`); exemplos acelerados
  (`dsg_stream` fonte leve, `dfr_greedyks` 5000→1500 obs, <5s); URL movida de `dfr_studd` corrigida
  (`urlchecker` 0 inválidas); `check_run.log` no `.Rbuildignore`/`.gitignore`.
- `cran-comments.md` criado (template para a submissão).
- **Fora do escopo do CRAN:** `lintr` tem ~140 lints de estilo **pré-existente** (detectores + arquivos
  REMIND) + 659 falsos positivos `object_usage` (pacote não instalado) → tratar com `styler::style_pkg()`
  à parte. `spelling` não instalado localmente (opcional).
- Pendente (autor): `win-builder`/`mac-builder`, workflows do GitHub, e a submissão ao CRAN.

### 2026-12-02 — F3: decisão D1 (`mt_f1` × `mt_fscore`) — unificar em `mt_fscore`
- Análise: `mt_f1()` e `mt_fscore(f=1)` dão o **mesmo valor quando definidos**, mas têm **contrato de
  borda diferente**. `mt_f1` devolve `0` quando há positivos e o conceito erra tudo (`TP=0, FP+FN>0`) e
  `NA` só quando não há positivo algum; `mt_fscore` devolve `NA` sempre que precision/recall é indefinido
  (confirmado empiricamente).
- Decisivo: os experimentos do Rodrigo passam `metric = mt_f1()` aos seletores `slct_error_metrics`/
  `slct_psi_then_error` (`msc-rodrigo/.../executar.R:33,36`), com teste unitário fixando o contrato. Um
  seletor precisa **penalizar** (0) um conceito que erra tudo, não **pular** (NA) — senão escolhe pior.
- **Decisão do autor: unificar numa só métrica — `mt_fscore` — com o contrato do Rodrigo** (pontuar 0,
  não `NA`, quando erra tudo havendo positivo; `NA` só sem positivo algum). O 0 "faz muito sentido em
  seleção de modelos" (penalizar, não pular). `evaluate.mt_fscore` reimplementado **por contagens**,
  `(1+f²)TP / ((1+f²)TP + f²FN + FP)`, válido para qualquer beta, mantendo a coerção robusta de rótulos
  (`.as_binary`: fator/char/numérico). `mt_f1` **removido** (fundido em `mt_fscore`; nada no heimdall o
  usava — só os experimentos do Rodrigo, que na migração passam `mt_fscore()`). Validado: casos de borda
  0/0/NA, fator 2/3, `test-metrics` 35/0/0, `test-validation` 20/20, `test-adp_retrain` 54/54, e2e
  `adp_recurrent` idêntico. `NEWS.md` registra a mudança de contrato (breaking, pois `mt_fscore` existia).
