# Histórico — heimdall (preparação para CRAN 1.4.0)

Relato cronológico do trabalho realizado na preparação da versão `1.4.0` do pacote
**heimdall** (CEFET/RJ, lab DAL) para atualização no CRAN e alinhamento de documentação ao
padrão `notebooks/` → `examples/` adotado no `daltoolbox` e no `harbinger`.

Os próximos passos ficam em `development/planejamento.md`. Ao concluir cada fase ou tarefa,
registramos o resumo aqui.

---

## 2026-12-01 — Diagnóstico inicial para atualização no CRAN (1.4.0)
- **Auditoria do repositório e do empacotamento:**
  - Confirmado que a base de código e os testes (`testthat::test_local()`) passam sem falhas,
    todas as 84 páginas em `man/*.Rd` possuem `\examples` e `\value` (exceto dataset
    `st_drift_examples.Rd`), sem `\dontrun{}`, e `daltoolboxdp` (em `Suggests`) está no CRAN.
  - Identificados bloqueios para o CRAN: `Rplots.pdf` versionado na raiz (495 KB), `notebooks/`
    fora do `.Rbuildignore` (já ajustado manualmente pelo Eduardo), URL 404 de repositório
    privado em `R/dfr_dde.R` / `man/dfr_dde.Rd` (`DominoDriftEffect`), e 3 exemplos de
    `eikmeans` excedendo 5 s no `R CMD check` (`eikmeans_test` 10.8s, `eikmeans` 9.5s,
    `dfr_eikmeans` 8.9s).
  - Verificado que o apontamento antigo de linha > 100 chars em `man/cpd_ensemble.Rd` já havia
    sido resolvido em commit anterior (`0` linhas > 100 chars em todos os `man/*.Rd`).
  - Mapeadas pendências da migração `Rmd/` → `notebooks/` + `conversor.R` (referências em
    `.github/workflows/python-backend.yaml`, `.gitattributes`, `CONTRIBUTING.md`,
    `development/testing/*.R`, 30 arquivos `.docx` legados em `examples/*/doc/`, checagem
    case-sensitive de `README.R` no `conversor.R`) e ausência de notebooks/exemplos para os
    18 novos detectores da 1.4.0.
- **Organização do acompanhamento:**
  - Criados `development/planejamento.md` e `development/historico.md` inspirados em
    `pydaltoolbox/develop/`.

## 2026-12-01 — Fase 1 concluída (bloqueios imediatos do CRAN)
- **Empacotamento e arquivos temporários:**
  - `.Rbuildignore`: `^notebooks$` (ajustado pelo Eduardo) + adicionado `^cran-comments\.md$`.
  - Removido `Rplots.pdf` da raiz do repositório e adicionado `Rplots.pdf` ao `.gitignore`.
  - Validado via `R CMD build --no-build-vignettes .` que o tarball contém apenas diretórios e
    arquivos padrão do CRAN (`DESCRIPTION`, `LICENSE`, `NAMESPACE`, `NEWS.md`, `R/`, `README.md`,
    `data/`, `inst/`, `man/`, `tests/`, `vignettes/`).
- **Documentação (`R/` e `man/`):**
  - `R/dfr_dde.R` e `man/dfr_dde.Rd`: removida a marcação `\url{}` do repositório privado
    `github.com/marcellnemeth/DominoDriftEffect` (404), substituída por `\code{...}`.
  - `R/dfr_eikmeans.R` e `man/{eikmeans,eikmeans_test,dfr_eikmeans}.Rd`: reduzidos os tamanhos
    de amostra dos exemplos para execução rápida abaixo de 5 s preservando a detecção de drift:
    - `eikmeans`: `9.55s` → **`0.18s`**
    - `eikmeans_test`: `10.82s` → **`0.32s`**
    - `dfr_eikmeans`: `8.94s` → **`0.24s`**
  - Verificado que nenhum arquivo `man/*.Rd` possui linha de `\examples` > 100 caracteres e que
    os 4 `.Rd` atualizados passam em `tools::checkRd()` com 0 problemas.
  - Executados `test-dde.R` e `test-eikmeans.R` com 0 falhas.
  - *Nota:* `roxygen2` não está instalado nesta sessão Windows local; ao rodar no dev container
    (com `roxygen2` 8.1.1), vale executar `roxygen2::roxygenise()` apenas para confirmar diff
    nulo nos `.Rd`.

## 2026-12-01 — Fase 2 concluída (reorganização `notebooks/` + `conversor.R`)
- **Remoção de artefatos Word legados:**
  - Removidos os diretórios `examples/1_detection/doc/` e `examples/2_online_prediction/doc/`
    (30 arquivos `.docx` legados).
- **Correção no `notebooks/conversor.R`:**
  - Linha 240 atualizada para `tolower(basename(rfile)) == "readme.r"`, evitando extrair
    `examples/r/Readme.R` para `notebooks/examples/Readme.Rmd`.
- **Atualização de referências `Rmd/` → `notebooks/` (e remoção de menções a `doc/`/Word):**
  - `.github/workflows/python-backend.yaml` (`Rscript notebooks/conversor.R`)
  - `.gitattributes` (comentário atualizado e linha `examples/**/doc/*.docx` removida)
  - `CONTRIBUTING.md`
  - `notebooks/examples/Readme.Rmd` e `examples/Readme.md`
  - `README.Rmd` e `README.md`
  - `development/testing/detectors_st.R` e `development/testing/online_prediction_st.R`
- **Validação:**
  - `git grep` confirmou 0 referências remanescentes a `Rmd/examples`, `Rmd/conversor`, `.docx`
    ou `Word document` fora de `development/` e 0 arquivos `.docx` sob `examples/`.

## 2026-12-01 — Fase 3 concluída (exemplos dos 18 novos detectores e documentação)
- **Notebooks de detecção (`notebooks/examples/1_detection/`):**
  - Criados os **18 novos notebooks** cobrindo todos os detectores da 1.4.0:
    `dfr_cosine`, `dfr_dde`, `dfr_eikmeans`, `dfr_ensemble`, `dfr_fastlr`, `dfr_greedyks`,
    `dfr_iks`, `dfr_indid`, `dfr_llr2`, `dfr_mcd`, `dfr_mmqt`, `dfr_onlinebcp`, `dfr_padd`,
    `dfr_proton`, `dfr_psi`, `dfr_qts`, `dfr_studd`, `dfr_wwaggr`.
- **Notebooks de predição online (`notebooks/examples/2_online_prediction/`):**
  - Criados os **13 novos notebooks** integrados ao `stealthy()` para todos os novos detectores
    compatíveis com a hierarquia `error_based`/`dist_based`/`mv_dist_based`:
    `dfr_fastlr`, `dfr_greedyks`, `dfr_onlinebcp`, `dfr_cosine`, `dfr_dde`, `dfr_eikmeans`,
    `dfr_iks`, `dfr_llr2`, `dfr_mcd`, `dfr_mmqt`, `dfr_padd`, `dfr_psi`, `dfr_qts`.
  - Os 5 detectores especializados/autônomos (`dfr_ensemble`, `dfr_indid`, `dfr_proton`,
    `dfr_studd`, `dfr_wwaggr`) ficam documentados em `1_detection/` com indicação explícita
    na tabela de `Readme.Rmd`.
- **Renderização e validação (`conversor.R`):**
  - Instalado `heimdall 1.4.0` em biblioteca temporária e renderizados todos os **31 novos
    notebooks** + `notebooks/examples/Readme.Rmd` via `notebooks/conversor.R`:
    - `1_detection`: 18/18 `.md`, `fig/` e `r/*.R` com **0 `## Error`**.
    - `2_online_prediction`: 13/13 `.md`, `fig/` e `r/*.R` com **0 `## Error`**.
    - Validação isolada (1 processo `Rscript` por script): **31/31 scripts `.R` passaram com
      0 falhas** (espelhando `.github/workflows/python-backend.yaml`).
- **Documentação geral:**
  - Atualizados `notebooks/examples/Readme.Rmd` e `examples/Readme.md` com todos os 33 drifters.
  - Atualizados `README.Rmd` e `README.md` (seções *Drifter outputs* e *Choosing what a detector
    monitors* cobrindo todos os 18 novos detectores).
  - Revisados `_pkgdown.yml` (já referencia todos os novos detectores e utilitários) e as 3
    vignettes em `vignettes/`.
