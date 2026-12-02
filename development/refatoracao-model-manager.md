# Planejamento de refatoração — família de modelos adaptáveis a desvio (ex-REMIND)

Plano para tratar os pontos levantados em [`classes.md`](classes.md) e as novas direções: reusar o
`daltoolbox` (transformações, SMOTE), clarificar `stealthy` × `remind`, repensar nomes e generalizar as
"decisões amarradas" com **linhas de experimento**.

É um planejamento para discussão — cada proposta traz uma recomendação e as decisões ficam marcadas.
Nada aqui foi aplicado ao código. Alvo: heimdall 1.5.0 (`d566413`), com os experimentos do
`msc-rodrigo` como banco de validação.

## Concordo com o diagnóstico

Sim — está confuso, e por motivos estruturais, não cosméticos:
- a peça mais central (`concept`) não é um tipo;
- pré-processamento, balanceamento e limites aprendidos estão **reimplementados à mão** sobre coisas
  que o `daltoolbox` já oferece como transformações;
- as variações de comportamento são **flags em string + `if/else`** (training_mode, history_rule,
  check_rank, rare_batches, history_order/init) e uma matriz de referências em `config.R`;
- os nomes não revelam as famílias (`remind`/`stealthy`/`manager`/`selector` sem prefixo; `slct_`,
  `memory_`, `mt_` cada um no seu padrão).

A boa notícia: quase tudo reduz a **reusar abstrações do `daltoolbox`** (`dal_base`, `dal_transform`,
`action()`, `fit()`/`transform()`) e trocar flags por **polimorfismo**.

---

## Princípios norteadores

1. **Compor, não fixar.** Pré-processamento e balanceamento viram uma **sequência de `dal_transform`**
   configurável, não `one-hot + zscore` cravado no código.
2. **Polimorfismo no lugar de flag.** Cada decisão (treino, limite, escolha, descarte) é um objeto com
   um método, não uma string lida por `if`.
3. **Reusar o `daltoolbox`.** `categ_mapping`, `zscore`/`minmax`, `bal_oversampling`, `sample_balance`,
   `action()` — já existem e são testados.
4. **Uma família, um prefixo.** Classes da mesma família compartilham prefixo e um construtor-base.
5. **Compatibilidade controlada.** Mudanças que alteram resultado exigem re-rodar os experimentos
   (`msc-rodrigo`); manter aliases depreciados por uma versão onde fizer sentido.

---

## Eixos de refatoração

### E1. Pré-processamento como pipeline de transformações  *(resolve: preproc espalhado; remove `caret`)*

**Hoje:** `remind_preprocess()` crava `caret::dummyVars` (one-hot) + `zscore`, mora no `remind`, e é
chamado de dentro dos seletores (`slct_ae`, `slct_psi_then_best`) — acoplando seletor ao interno do
modelo. O `stealthy` tem `.stealthy_project_batch()` com o mesmo papel.

**Proposta:** o modelo recebe uma **lista de `dal_transform`** (ex.: `list(categ_mapping(...),
zscore())`). Introduzir um `trans_pipeline(steps)` (um `dal_transform` que faz `fit`/`transform` em
sequência) — candidato a entrar no próprio `daltoolbox`. O `concept` guarda o pipeline **ajustado**; a
projeção vira um método (`project(concept, x)`), usado por modelo e seletores igualmente. O `stealthy`
usa o mesmo componente.

**Ganhos:** tira `caret` do `Imports`; preprocess configurável (quem quiser só normalizar, ou trocar o
encoder, passa outra lista); seletores deixam de depender do interno do modelo.

**Decisão:** `trans_pipeline` entra no `daltoolbox` ou fica local no heimdall? (Recomendo `daltoolbox`.)

### E2. Balanceamento via `daltoolbox`  *(resolve: dep. não declarada `smotefamily`; família `memory`)*

**Hoje:** `memory_oversampling` usa `smotefamily::SMOTE` (não declarado no `DESCRIPTION`);
`memory_undersampling` faz undersampling à mão. A classe `memory_manager` mistura **dois papéis**:
guardar a janela de dados do conceito **e** balancear o treino.

**Proposta:** separar os papéis.
- *Janela de dados* continua no conceito (um buffer simples).
- *Balanceamento* vira **mais um passo do pipeline de treino**, usando o `daltoolbox`:
  `bal_oversampling(method="smote")` (tem SMOTE-NC p/ nominais) e `sample_balance(method="down")`.
Assim a família `memory_*` praticamente some: "balancear" passa a ser "incluir (ou não) um transform de
balanceamento na linha de treino".

**Ganhos:** remove `smotefamily`; unifica no `daltoolbox`; elimina três classes com um conceito
(transform).

**Decisão:** o SMOTE do REMIND balanceia **depois** do one-hot (dummies numéricas); o `bal_oversampling`
sabe tratar nominais (SMOTE-NC) **antes**. Padronizar em qual ponto? (Afeta resultado → re-validar.)

### E3. `concept` como classe  *(resolve: list sem tipo; history/cache soltos)*

**Hoje:** `remind_concept()` devolve uma `list` manipulada por manager, seletores e remind; `history`
e `cache` são dicionários por chave de seletor; `slct_history_*` solta em `ac_selector.R`.

**Proposta:** classe S3 (sobre `dal_base`) para o conceito, com construtor e acessadores, encapsulando
modelo, pipeline ajustado, janela, limiar, `version`, `uid/slot/qty`. A lógica de limite aprendido vira
um pequeno componente próprio — um objeto **`learned_limit`** (fixo ou quantil) que cada seletor compõe
e que guarda a própria história — em vez do dicionário por string dentro do conceito.

**Ganhos:** manager e seletores passam a falar com uma interface, não com campos de uma list; os limites
aprendidos deixam de ser estado solto.

### E4. Seletor: separar os dois papéis  *(resolve: `select_model()` sobrecarregado)*

**Hoje:** `selector` serve como `model_selector` **e** `model_deleter`, com `select_model()` tendo duas
assinaturas e dois retornos.

**Proposta:** dois contratos explícitos — um para **escolher** um conceito para reusar
(`choose`/`select`) e outro para **descartar** um slot (`evict`). `slct_less_used`/`slct_redundant`
passam a ser *evictors*; os demais, *selectors*. Podem herdar de uma base comum, mas com genéricos
distintos.

### E5. `stealthy` × `remind`: o que é cada um, e base comum  *(resolve: a confusão)*

**O que são (hoje):**
- **`stealthy`** — embrulha **um** modelo + um detector. No desvio, descarta os dados e **retraina um
  único modelo**. Não tem memória de regimes passados. É adaptação de **conceito único**.
- **`remind`** — embrulha uma *fábrica* de modelos + detector + um **repositório de conceitos**. No
  desvio, guarda o conceito atual e **reusa** um conceito guardado que case com o lote (ou cria novo).
  Lida com **conceitos recorrentes**.

**Relação:** `remind` **generaliza** `stealthy`. Um `remind` com repositório de 1 slot, sem reuso e
`training_mode="retrain"` é essencialmente o `stealthy`. Hoje são duas implementações paralelas que
repetem: projeção do lote, warmup, alimentação do detector (`drifter_input`, já unificado), laço
fit/predict.

**Proposta:** uma **classe base abstrata de "modelo adaptável a desvio"** que detém (modelo/fábrica,
detector, pipeline de projeção, warmup) e o esqueleto `fit()/predict()`; `stealthy` e `remind` viram
**duas estratégias** sobre ela — a variação é a **gestão de conceitos** (nenhuma × repositório). Isso
também encaixa a ideia de linha de experimento (E6).

**Decisão:** fundir numa base compartilhada agora, ou só documentar a relação e unificar depois?
(`stealthy` é estável e recém-preparado p/ CRAN — ver riscos.)

### E6. Linhas de experimento: o `fit` como workflow de atividades  *(resolve: decisões amarradas)*

**DECIDIDO** (discussão de 2026-12-02, com o autor da AEL). Modelado fielmente ao formalismo de
**Algebraic Experiment Line** (Marinho et al., *FGCS* 68:111–127, 2017): o `fit` é uma **linha de
experimento** — um workflow de **atividades**, com pontos de **variabilidade**, atividades
**opcionais** e **regras de composição**. Abaixo, o planejamento definitivo.

**Hoje:** o comportamento vem de strings + `if/else` espalhados — `training_mode`
(static/retrain/incremental), `history_rule`, `check_rank`, `rare_batches`, `history_order/init` — e as
"referências" (REMIND-I/E, incremental, retreino, estático, reset) são uma matriz em `config.R`
(`REFERENCIA`/`VIGENTE`) que mistura *quais abordagens* com *quais parâmetros*.

#### Mapeamento AEL → `fit`

O esqueleto `detectar → gerir → treinar → limiar → registrar` é um **workflow**; cada etapa é uma
**atividade** que consome o estado (`concept` + lote + estado do modelo) e produz o estado atualizado.
O "schema" de uma atividade é **o que ela lê e escreve no estado**; preservá-lo é o que permite compor
e **suprimir** atividades.

- **Variabilidade (ponto de variação + variantes, Def. 10/18/19):** atividade com mais de uma
  *abordagem*; a derivação escolhe **uma** variante.
  - `treinar` → `train_static` / `train_retrain` / `train_incremental` (ex-`training_mode`);
  - `gerir` → `concept_pool` × `concept_pool_inactive`; `selector` e `evictor` como pontos aninhados;
  - `detectar` → os `dfr_*`;
  - ranqueamento do check → `rank_ratio` / `rank_psi` (ex-`check_rank`).
- **Opcionalidade (incluir/suprimir + preservação de schema, Def. 9/16):** suprimir = deixar o estado
  passar inalterado = **elemento neutro / identidade** (o padrão das transformações-identidade do
  `daltoolbox`). Uma **única** classe-identidade `state → state` serve a todos os pontos opcionais.
  - `rare_batches="keep"` → suprimir o Filtro "descartar lote raro"; `"drop"` → incluí-lo;
  - `history_rule="always"` → suprimir o gate "só registrar sem desvio"; `"no_drift"` → incluí-lo;
  - `check=NULL` → suprimir a atividade de check (já é assim);
  - passos `one_hot`/`zscore` (E1) → opcionais, dropáveis.
- **Regras de composição (Def. 20–22):** os `stop()` espalhados viram regras `α→β` validadas **na
  montagem da linha** (derivação), não `if` de runtime:
  - `history_order="after" → history_init="blocks"` ([ac_manager.R](../R/ac_manager.R));
  - `history_init="blocks" → train_size ≥ 2·lote` ([ac_remind.R](../R/ac_remind.R));
  - `train_incremental → epochs ≥ 1`; `check` deve ser `slct_psi`.
- **Derivação × instanciação (Def. 12/13):** separar os dois níveis que o `config.R` conflava.
  - *Derivação* (`el→aw`): escolher abordagens — é o **método de referência** (REMIND_I/E, baselines);
  - *Instanciação* (`aw→cw`): ligar a parâmetros (`max_psi`, `tol_quantile`, `n_slots`, `epochs`, …).
  - Uma referência é uma **linha derivada** (abordagens fixadas) que se **instancia** com parâmetros —
    não um "preset opaco". O `REFERENCIA`+`VIGENTE` do `msc-rodrigo` encolhe para isso.

#### Hierarquia e escopo das classes (regra fixo × alternativa)

Base comum renomeada (ver E5): **`drift_workflow`** — a *família de workflows de adaptação a desvio*
(a linha de experimento no sentido abstrato). Detém o estado do processo (`drift_method`, warmup,
`verbose`, `drifted`, relato) e o passo compartilhado de drift; **não** detém um backbone concreto.
`adp_retrain` e `adp_recurrent` são **duas linhas concretas** (backbones próprios) dessa família. Isso
liberta `concept` para ser uma abstração de **escopo concept**, não confundida com a classe.

Três escopos — e **o nome de cada atividade segue a abstração de que ela depende, não a classe que
hoje a usa**:

| Escopo | Dono | Atividades |
|---|---|---|
| **workflow de drift** | base `drift_workflow` | admissão de lote raro; detector (`dfr_*`); passo de drift |
| **concept** | `concept` (E3) | `train_*`; `selector`/`evictor`/`concept_pool`; limite aprendido; gate de histórico; `rank_*` |
| **universal** | — | elemento neutro / identidade `state → state` |

**Fronteira que evita o arrependimento:**
- abordagem nova num ponto de variação (novo `train_*`, `slct_*`, …) = **nova classe-variante** na
  camada certa, plugável — **nunca** um novo modelo, **nunca** toca no backbone;
- atividade opcional nova (preservando schema) = adicionar à linha como opcional;
- **`adp_recurrent_alternative` só se justifica quando muda o backbone** (atividade nova na espinha
  obrigatória, ou `DepEL`/ordem diferente) — aí é outra *linha*, não outra derivação da mesma linha.
- **Prefixo de contexto** (atrelar o nome a `adp_recurrent`) fica **reservado** ao caso em que uma
  atividade precise ler um campo *privado* de `adp_recurrent`. Se isso aparecer, é alarme de que o
  backbone está vazando estado: a decisão prudente é **consertar o vazamento** (passar pelo contrato),
  não batizar o vazamento. Hoje nenhuma atividade de E6 precisa disso (todas falam com
  `concept`/`model`/`batch`).

#### Escopo de execução — (i) agora, (ii) evolução

- **(i) Mínima e fiel (esta fase):** converter o que ainda é string em variantes/opcionais
  reaproveitando os padrões existentes (`dal_transform`/`action`; identidade como neutro); lift dos
  `stop()` para regras de composição; referências como **derivação + instanciação** separadas.
  Backbone intacto (template method em cada subclasse). **Comportamento idêntico** → não força re-rodar
  por si só. Inclui o **rename `adaptive_model → drift_workflow`** (sem alias, conforme política do
  autor; classe nova da E5, custo baixo).
- **(ii) Evolução documentada:** contrato de atividade **uniforme** para *todas* as etapas do backbone
  (cada stage um objeto com schema explícito de leitura/escrita do estado), abrindo caminho para anexar
  operadores algébricos/proveniência. Migrar para (ii) **não** exige `adp_recurrent_alternative` — é
  crescer o contrato, não trocar a espinha. Também aqui caberia modelar o `nrm_memory` do `adp_retrain`
  como atividade de normalização online, o que permitiria `adp_retrain` colapsar em derivação (ver E5).

**Ganhos:** acabam os `if (training_mode == ...)`; criar uma variante nova é uma classe plugável, sem
tocar no núcleo; `config.R` do `msc-rodrigo` deixa de ser matriz e passa a derivar+instanciar linhas.

**Relação `adp_retrain` × baselines:** os baselines (`incremental`/`retreino`/`estatico`/`reset`) são
**derivações da linha `adp_recurrent`** (via `concept_pool_inactive`); `adp_retrain` segue como linha
separada (backbone próprio, `nrm_memory`). A base os une como *família*, sem forçar um backbone só.

### E7. Nomenclatura e prefixos de família  *(resolve: nomes ruins; `remind` péssimo)*

Esquema **proposto** (a combinar). Detectores já são `dfr_*`; manter.

| Família | Hoje | Proposta (prefixo) | Observação |
|---|---|---|---|
| Modelo adaptável (base) | — | `adp_base` / classe `adaptive` | base de E5 |
| Adaptação de modelo único | `stealthy` | `adp_single` (ou `adp_retrain`) | ex-stealthy |
| Gestão de conceitos recorrentes | `remind` | `adp_recurrent` / `adp_concept` | ex-`remind` |
| Repositório de conceitos | `manager`/`manager_inactive` | `rep_*` (`rep_concepts`, `rep_none`) | ex-manager |
| Conceito | `concept` (list) | `concept` (classe) | E3 |
| Seletor (escolher) | `selector`, `slct_*` | `slct_*` (manter) | E4 |
| Descartador (evict) | `slct_less_used/redundant` | `evt_*` | E4 |
| Limite aprendido | `slct_history_*` | `lim_*` (`lim_fixed`, `lim_quantile`) | E3 |
| Balanceamento | `memory_*` | (dissolve em `bal_*`/`sample_balance` do daltoolbox) | E2 |
| Métricas | `mt_f1`, `cm_metrics`, `f1_agregado` | `mt_*` + `f1_aggregate` | E8 |

Sobre **`remind`**: é acrônimo da dissertação, não revela a função. Alternativas para a classe pública:
`adp_recurrent`, `adp_concept`, `recurring_concepts`. (Decisão de nome é de vocês; posso manter
`remind` como alias depreciado por uma versão.)

### E8. Métricas (D1/D4 do plano de migração)

- **`f1_agregado` → `f1_aggregate`** (único símbolo em pt; renomear, com alias por uma versão).
- **`mt_f1` × `mt_fscore`:** o heimdall já tem `mt_fscore`. Avaliar convergir para ele (os seletores
  ERR/HYB dependem do contrato "NA quando não há positivo" — confirmar que `mt_fscore` atende ou
  parametrizar). Recomendo convergir e aposentar `mt_f1`.

---

## Ordem de execução sugerida (fases)

Cada fase deve deixar o pacote carregando e os testes passando; as que mudam resultado exigem re-rodar
os experimentos do `msc-rodrigo`.

1. **Sem efeito em resultado — base técnica.** E8 (renomear/aliases) + declarar deps + extrair o
   `trans_pipeline`/`project()` (E1) mantendo o comportamento atual (one-hot + zscore como pipeline
   default).
2. **Transforms do daltoolbox (E1/E2).** Trocar `caret`→`categ_mapping`, `smotefamily`→`bal_oversampling`,
   undersampling→`sample_balance`. **Muda resultado** → re-validar.
3. **`concept` como classe + `learned_limit` (E3)** e **separar selector/evictor (E4).** Refactor
   interno, idealmente sem mudar resultado (testes de regressão com o exemplo mínimo).
4. **Base comum `adp_*` + estratégias/linhas de experimento (E5/E6).**
5. **Renomeações de família (E7)** com aliases depreciados.

## Decisões em aberto (consolidado)

- D-nomes: aprovar/ajustar o esquema de E7 (em especial o novo nome de `remind`).
- D-escopo-stealthy: fundir `stealthy` na base agora (E5) ou depois?
- D-pipeline: `trans_pipeline` e a "linha de experimento" entram no `daltoolbox` ou ficam no heimdall?
- D-balanceamento: ponto de aplicação do SMOTE (antes/depois do one-hot) — E2.
- D-mt_f1: convergir para `mt_fscore` ou manter `mt_f1`?
- D-compat: manter aliases depreciados por quantas versões?

## Riscos

- **Re-validação dos experimentos:** E2 (e possivelmente E6) mudam números; some-se à mudança já
  pendente dos detectores 1.4.0 (defaults de kswin/cusum/ecdd). Planejar uma rodada de re-execução.
- **Estabilidade do `stealthy`/CRAN:** foi preparado para 1.4.0; mexer nele (E5) pede testes de
  regressão fortes (a suíte `test-stealthy.R` já existe e passa).
- **Dois repositórios:** heimdall é a fonte; o `vendor_heimdall/` do `msc-rodrigo` precisa ser
  re-sincronizado a cada fase que toque detectores/transforms.
- **daltoolbox como dependência de mais:** reusar transforms/SMOTE do daltoolbox aumenta o acoplamento
  a ele (já é `Imports`), o que é aceitável e desejado aqui.

---

## Log de execução

### Feito (heimdall, validado: `load_all`, `test-stealthy` e exemplo mínimo com 2 conceitos)

- **E8** — `f1_agregado` → **`f1_aggregate`**; `f1_agregado` mantido como **alias depreciado**.
- **E2 (oversampling)** — `memory_oversampling` passou a usar **`daltoolbox::bal_oversampling()`**
  (SMOTE do daltoolbox, com SMOTE-NC para nominais) no lugar de `smotefamily::SMOTE`. Elimina a
  dependência não declarada. Teste: 50/10 → 50/50, colunas e níveis preservados.

> Mudança de comportamento: o SMOTE do daltoolbox não é idêntico ao do `smotefamily` → quando as
> grades forem re-executadas, os números do seletor/memória com oversampling podem mudar.

Só o **heimdall** foi tocado. O `msc-rodrigo/R` (cópia da dissertação) e o `vendor_heimdall/` seguem
congelados de propósito, para não quebrar a reprodutibilidade antes da re-validação deliberada.

### Feito — E7 (renomeação de família), **sem** aliases (quebra proposital)

Por decisão do autor, os nomes antigos foram **removidos** (sem alias depreciado): o código que ainda
usa os nomes velhos quebra de imediato, para ser corrigido agora. O rename foi propagado em todo o
repositório (código, mensagens, descrições, vignettes, README, notebooks e exemplos). Mantidas apenas
notas "(formerly named ...)" nas descrições, como registro da mudança.

Nomes decididos e aplicados:

| Antigo | Novo |
|---|---|
| `remind` | **`adp_recurrent`** |
| `stealthy` | **`adp_retrain`** |
| `manager` / `manager_inactive` | **`concept_pool`** / **`concept_pool_inactive`** |
| `slct_less_used` / `slct_redundant` | **`evt_least_used`** / **`evt_redundant`** |
| `f1_agregado` | **`f1_aggregate`** |

Classe-base ancestral decidida: **`adaptive_model`** (ainda a *criar* em E5). Validação: `load_all`,
`test-adp_retrain` (54/54), `test-validation` (20/20) e exemplo mínimo cria 2 conceitos com os nomes
novos (os antigos não existem mais). Helpers internos `remind_*` (do `adp_recurrent`) e o campo
`model_manager` foram mantidos por ora; os helpers do `adp_retrain` foram renomeados para
`.adp_retrain_*`.

### Pendente — precisa de decisão sua

- **E5 (criar a base `adaptive_model` e fundir `adp_retrain`+`adp_recurrent` nela)** — você marcou como
  "agora ou depois"; o nome da base já está escolhido (`adaptive_model`).

### Feito — E1 (pré-processamento como pipeline de transformações)

- Novos `dal_transform`: **`one_hot()`** (one-hot *fit-ável*, colunas consistentes, categoria não vista
  → ignorada, ausente → 0; envolve os helpers `.one_hot_*` de `utils.R`, já usados pelo `adp_retrain`)
  e **`trans_pipeline(steps)`** (encadeia transforms: `fit` em sequência, `transform` em sequência).
- O `adp_recurrent` recebe `preprocess` (default `trans_pipeline(list(one_hot(), zscore()))`) no lugar
  do `norm_class`; o conceito guarda a **pipeline ajustada** (não mais `oh_model`+`norm_model`).
- `project_concept(concept, x)` é o único ponto de projeção (modelo, detector e seletores usam) —
  acabou o acoplamento dos seletores ao interno do `adp_recurrent`.
- **`caret` removido** dos Imports (o one-hot agora é do heimdall/daltoolbox).
- Mudança de comportamento: o balanceamento passou a ocorrer **depois** da projeção (sobre os dados
  normalizados) e o normalizador é ajustado na janela **não balanceada**. Com `memory_basic` (sem
  balanceamento) o resultado é **idêntico** ao anterior — validado: e2e reproduz os mesmos conceitos e
  F1; com `undersampling`/`oversampling` os números podem mudar (re-rodar as grades).
- Validação: `load_all`, `one_hot` com categoria não vista, `trans_pipeline`, e2e `memory_basic`
  idêntico, `undersampling` roda, `test-adp_retrain` 54/54, `test-validation` 20/20.
- Pendente de E5: fazer o `adp_retrain` usar a mesma `trans_pipeline`/`project` (hoje ainda usa
  `.one_hot_*` + `norm_model` próprios).

### Feito — E3 (`concept` como classe + `learned_limit`)

- **`concept` virou classe S3**: `new_concept()` no lugar do `list()` literal; `project()` é um generic
  com método `project.concept()` (único ponto de projeção).
- **`learned_limit`**: a lógica de `slct_history_*` (fixa ou quantil, com *pooling* entre conceitos)
  foi encapsulada num componente `learned_limit` que cada seletor compõe (`limit_record/value/init/empty`).
  As estatísticas por conceito seguem em `concept$history[[key]]` — armazenamento compartilhado que o
  *pooling* exige (não dá para mover 100% para dentro do `learned_limit`).
- Validação: `load_all`, `learned_limit` unit, e2e **fixo idêntico** ao anterior, e2e **com limite
  aprendido** (`max_psi=NULL`, `history_init="blocks"`, check aprendido) roda criando conceitos,
  `test-adp_retrain` 54/54, `test-validation` 20/20.

### Feito — E4 (separar selector × evictor)

- Dois contratos: `select_model()` na base `selector` (escolher conceito) e um novo generic `evict()`
  na nova base `evictor` (escolher o slot a substituir). `evt_least_used`/`evt_redundant` migraram de
  `selector` para `evictor` e implementam `evict()`. O `concept_pool` usa `evict(model_deleter, ...)`.
- Validação: `load_all`, e2e `n_slots=4` idêntico, e2e `n_slots=1` (pool cheio → `evict` exercitado)
  com `evt_least_used` e `evt_redundant`, `test-adp_retrain` 54/54, `test-validation` 20/20.

### Feito — E5 (base comum `adaptive_model`)

- Classe-base **`adaptive_model`** (em `ac_adaptive.R`): ancestral de `adp_retrain` (ex-stealthy) e
  `adp_recurrent` (ex-remind), com o estado comum (`drift_method`, `warmup_size`, `verbose`, `drifted`).
  Ambos agora são `c("adp_*", "adaptive_model")` e `inherits(x, "adaptive_model")` vale.
- Passo de drift compartilhado **`adaptive_detect()`**: alimenta o detector (`drifter_input`), lê o
  desvio e reseta — captura o `drifter_output` antes do reset (o `adp_retrain` usa para diagnóstico).
  `remind_drift()` e `fit.adp_retrain()` passaram a usá-lo.
- **NÃO** unifiquei o pré-processamento do `adp_retrain` na `trans_pipeline`: ele suporta normalizador
  online (`nrm_memory`, acumulado por lote), que a `trans_pipeline` atual não modela (não re-ajusta no
  `transform`). É uma diferença legítima; unificar exigiria uma pipeline com normalizador online — fica
  como decisão futura, não duplicação a eliminar.
- Validação: `load_all`, `inherits` nos dois, e2e `adp_recurrent` idêntico, `test-adp_retrain` 54/54
  (cobre fit/drift/reporting), `test-validation` 20/20.

### Em andamento — E6-(i) (`fit` como workflow de atividades; flags → classes)

Cada passo foi validado como **comportamento idêntico** (comparação new × old via `git stash`, com
cenários que exercitam os dois ramos de cada flag) e commitado/pushado.
- **Base `adaptive_model → drift_workflow`** (`31252e5`): a família de workflows de adaptação a desvio;
  `adaptive_detect → drift_step`; `ac_adaptive.R → ac_drift_workflow.R`. Liberta `concept` (escopo
  concept). Sem alias.
- **`training_mode → train_*`** (`c995a7d`): `ac_trainer.R` com `model_trainer` + `train_static()`
  (neutro), `train_retrain()`, `train_incremental(epochs)`; generic `advance_concept()`. O 1º treino de
  um conceito novo é backbone; a evolução delega ao trainer. `epochs_incremental` migrou para dentro de
  `train_incremental`. `slct_ae` usa `inherits(trainer,"train_incremental")`; callback `trainer →
  fit_block`.
- **`rare_batches`/`history_rule` → atividades opcionais** (`ac_policy.R`): admissão de lote
  (`rare_keep` neutro / `rare_drop`, generic `rare_dropped()`, escopo drift_workflow) e registro de
  limite (`rec_always` neutro / `rec_stable`, generic `record_limits()`, escopo concept).
- **`check_rank → concept_ranker`** (em `ac_selector.R`): `rank_ratio()` / `rank_psi()`; generic
  `rank_criterion()` (sem neutro: ambos são critérios reais).
- **Regras de composição:** a maioria já estava no lugar certo (validações de tipo no construtor; a
  regra inter-atividade `history_order="after" → history_init="blocks"` no construtor do `concept_pool`).
  Formalizei a precondição de atividade `train_incremental → epochs ≥ 1` no próprio construtor. O guard
  `history_init="blocks" → train_size ≥ 2·lote` é data-dependente (batch só é conhecido no 1º treino) —
  fica como guard de runtime. Um conjunto `Rl` formal só se justifica se surgirem regras inter-atividade
  (evolução ii).
- **Referências como derivação + instanciação** (`ac_reference.R`): construtores nomeados que fixam a
  *derivação* (variantes de atividade) e expõem os *parâmetros* (method, train_size, tuning) com os
  **defaults do artigo**. Duas famílias (decisão do autor): baselines gerais `adapt_*`
  (`adapt_static`/`adapt_retrain`/`adapt_incremental`/`adapt_reset`, derivações degeneradas sobre
  `concept_pool_inactive`) e o método recorrente `recurrent_*` (`recurrent_incremental` = REMIND-I,
  `recurrent_ensemble` = REMIND-E, sobre `concept_pool`). Mapeados fielmente ao `config.R`
  (undersampling, `history_init="blocks"`, `rare_drop`, `rec_always`, `tol_quantile=0.8`, `n_slots=20`…).
  Smoke test: os 6 montam e rodam, comportamentos distintos (baselines = conceito único/reset;
  `recurrent_*` = reuso recorrente). **E6-(i) COMPLETO.** Falta: encolher o `config.R` do msc-rodrigo
  para chamar os construtores (fora do heimdall) e re-rodar os experimentos.

### Pendente — próximas fases

- **E6** (resto de i) — referências como derivação+instanciação (ver "Em andamento — E6-(i)").
- **E6-(ii)** (evolução documentada na seção E6) — contrato de atividade uniforme + identidade única
  `state → state`; `nrm_memory` como atividade de normalização online.
- **mt_f1 × mt_fscore** (D1): mantive `mt_f1`; convergir muda o comportamento dos seletores ERR/HYB.
- **adp_retrain na trans_pipeline / `nrm_memory` como atividade** (ver E5 e E6-(ii)).
