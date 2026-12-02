# Planejamento — heimdall (fechar a 1.5.0)

Documento vivo: **somente o que falta**. O concluído vai para `development/historico.md`; o mapa de
classes está em `development/classes.md`; o desenho da refatoração, em
`development/refatoracao-model-manager.md`; o contexto de retomada, em `development/nextprompt.md`.

**Estado atual:** `main`, versão `1.5.0`. REMIND incorporado; refatoração E1–E8 + E6-(i) concluída
(ver histórico). Testes verdes (`test-adp_retrain` 54/54, `test-validation` 20/20). Prioridade do
autor: **fechar o heimdall primeiro** (antes de mexer no `msc-rodrigo`).

---

## F1 — Reconciliar a documentação com a API nova  *(bloqueia o CRAN da 1.5.0)*

- [ ] **`NEWS.md`**: criar a seção **`# heimdall 1.5.0`** documentando: incorporação do REMIND (model
  manager), as renomeações sem alias (`stealthy→adp_retrain`, `remind→adp_recurrent`,
  `manager→concept_pool`, `slct_less_used/redundant→evt_*`, `f1_agregado→f1_aggregate`), as flags que
  viraram classes (E6: `train_*`, `rare_*`, `rec_*`, `concept_ranker`), e a nova API de referências
  (`adapt_*`, `recurrent_*`). Deixar claro o que **quebra** para quem usava a 1.4.x.
- [ ] Confirmar que `README`, vignettes e notebooks (já migrados para a API nova no E7) continuam
  coerentes após E6 — reexecutar `Rscript notebooks/conversor.R` e conferir 0 `## Error`.

## F2 — Exemplos/notebooks da API de model manager  *(lacuna de documentação)*

Hoje há notebooks dos detectores (`1_detection/`) e de predição online com `adp_retrain`
(`2_online_prediction/`), mas **nenhum** para a gestão de conceitos recorrentes.
- [ ] Criar notebook(s) de `adp_recurrent` / `recurrent_incremental` (REMIND-I) mostrando reuso de
  conceitos recorrentes; idealmente um baseline `adapt_*` para contraste.
- [ ] Renderizar via `conversor.R` e validar execução isolada.

## F3 — Decisão D1: `mt_f1` × `mt_fscore`

- [ ] Decidir convergir para `mt_fscore` (heimdall já o tem) ou manter `mt_f1`. Os seletores ERR/HYB
  dependem do contrato "NA quando não há positivo" — confirmar que `mt_fscore` atende ou parametrizar.
  Recomendação anterior: convergir e aposentar `mt_f1` (muda comportamento → re-validar).

## F4 — Validação completa e submissão ao CRAN (1.5.0)

Objetivo: 0 errors, 0 warnings, 0 notes em todos os ambientes alvo.
- [ ] `lintr::lint_package()` (com o pacote instalado, `LINTR_ERROR_ON_LINT=true`) → 0 lints.
- [ ] `urlchecker::url_check()` e `spelling::spell_check_package()` → 0 problemas.
- [ ] `R CMD build` (com vignettes) + `R CMD check --as-cran` (`NOT_CRAN` desativado) → 0/0/0 e tempos ok.
- [ ] Workflows verdes no GitHub Actions (`R-CMD-check`, `lint`, `python-backend`, `repository-checks`,
  `pkgdown`).
- [ ] `win-builder` (`check_win_devel`/`check_win_release`) e `mac-builder` (`check_mac_release`).
- [ ] `cran-comments.md` com ambientes e resumo das mudanças da 1.5.0.
- [ ] Submeter ao CRAN; após publicação, tag/release `v1.5.0` e validar `gh-pages`.

---

## Evolução documentada (não bloqueia a 1.5.0)

- **E6-(ii)** — contrato de atividade **uniforme** para todo o backbone do `fit` (cada etapa um objeto
  com schema explícito de leitura/escrita do estado) + a **identidade única `state → state`** (hoje cada
  família tem seu neutro); e `nrm_memory` como atividade de normalização online, o que permitiria
  `adp_retrain` colapsar em derivação de `adp_recurrent`. Desenho em `refatoracao-model-manager.md` (E6).
- **`adp_retrain` na `trans_pipeline`** — depende da pipeline com normalizador online (ver E6-ii).

## Convenções permanentes

- **Sem alias para nomes antigos** (decisão do autor): o código quebra de propósito para quem usa a API
  velha; documentar a quebra no `NEWS.md`.
- **Nomenclatura por abstração:** o nome de uma atividade segue a abstração de que ela depende
  (`drift_workflow`/`concept`), nunca a classe que a usa; prefixo de contexto só contra vazamento de estado.
- **Fidelidade de comportamento:** toda refatoração sem mudança de resultado é comprovada por comparação
  new × old (e2e + testes); mudanças de resultado exigem re-rodar os experimentos do `msc-rodrigo`.
- **Roxygen2:** `man/` e `NAMESPACE` sempre regenerados de `R/` via `roxygen2::roxygenise()`.
- **Editar com a ferramenta Edit (não `sed -i`):** `sed -i` troca fim-de-linha e faz o git marcar todos
  os `.R` como modificados.
- **Autorização:** sem `git push`/release/submissão CRAN sem autorização explícita do autor.
