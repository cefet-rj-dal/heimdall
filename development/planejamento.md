# Planejamento — heimdall 1.4.0 (atualização CRAN e documentação)

Somente o que está em aberto ou em andamento. O que já foi concluído fica registrado em
`development/historico.md`. Ao concluir cada fase ou tarefa, mover o relato para
`historico.md` e atualizar este arquivo.

**Estado de partida:** pacote `heimdall` na versão `1.4.0` (branch `main`), com 30 detectores
em `R/dfr_*.R` (12 clássicos + 18 novos detectores validados em `development/validation/`),
suíte `testthat` verde e **Fases 1, 2 e 3 concluídas** (ver `development/historico.md`).

---

## Fase 1 — Corrigir bloqueios imediatos do CRAN (CONCLUÍDA)
Ver relato completo em `development/historico.md`. Tarball limpo (sem `Rplots.pdf` nem `notebooks/`), URL 404 de `dfr_dde` removida de `\url{}`, exemplos de `eikmeans` reduzidos para `< 0.35s` cada e `.Rd` validados.

---

## Fase 2 — Concluir a reorganização `notebooks/` + `conversor.R` (CONCLUÍDA)
Ver relato completo em `development/historico.md`. 30 `.docx` legados removidos, `notebooks/conversor.R` corrigido para `readme.r` case-insensitive e todas as referências de `Rmd/` e `doc/` atualizadas no CI, `.gitattributes`, `CONTRIBUTING.md`, `README`, `examples/Readme.md` e scripts de teste. *(Pendente apenas `git add` + `git commit` das mudanças pelo Eduardo.)*

---

## Fase 3 — Completar exemplos e documentação da versão 1.4.0 (CONCLUÍDA)
Ver relato completo em `development/historico.md`. Criados e renderizados 31 novos notebooks (18 em `1_detection/` + 13 compatíveis com `stealthy()` em `2_online_prediction/`), 0 erros em `.md` e 31/31 scripts `.R` verdes em execução isolada; `notebooks/examples/Readme.Rmd`, `examples/Readme.md`, `README.Rmd` e `README.md` atualizados; `_pkgdown.yml` e `vignettes/` revisados. *(Nota: reexecutar `Rscript notebooks/conversor.R` completo no dev container/CI para regerar também `dfr_aedd` com o backend Python.)*

---

## Fase 4 — Validação completa e submissão ao CRAN
Objetivo: garantir 0 errors, 0 warnings e 0 notes em todos os ambientes alvo antes do envio.
- [ ] Rodar `lintr::lint_package()` com `heimdall` instalado (`LINTR_ERROR_ON_LINT=true`) → 0 lints.
- [ ] Rodar `urlchecker::url_check()` e `spelling::spell_check_package()` → 0 links quebrados.
- [ ] Rodar `R CMD build` (com vignettes) e `R CMD check --as-cran` com `NOT_CRAN` **desativado** → 0 errors, 0 warnings, 0 notes e tempo total adequado ao CRAN.
- [ ] Confirmar workflows verdes no GitHub Actions (`R-CMD-check`, `lint`, `python-backend`, `repository-checks`, `pkgdown`).
- [ ] Validar no `win-builder` (`devtools::check_win_devel()`, `check_win_release()`) e `mac-builder` (`devtools::check_mac_release()`).
- [ ] Redigir `cran-comments.md` com ambientes testados, resumo das mudanças da 1.4.0 e confirmação dos checks.
- [ ] Submeter ao CRAN (`devtools::submit_cran()` ou formulário web), confirmar e-mail do mantenedor e, após publicação, criar tag/release `v1.4.0` e validar `gh-pages`.

---

## Convenções permanentes
- **Documentação executável:** fontes em `notebooks/`, artefatos renderizados em `examples/` via `Rscript notebooks/conversor.R` (somente `.md`, `fig/` e `r/*.R`; sem Word/`.docx`), espelhando `daltoolbox` e `harbinger`.
- **Roxygen2:** manter `man/` e `NAMESPACE` sempre regenerados a partir de `R/` via `roxygen2::roxygenise()`.
- **Qualidade:** zero lints no `lintr::lint_package()`, exemplos `< 5s` no `R CMD check --as-cran`, zero URLs quebradas, nenhum arquivo temporário (`Rplots.pdf`, logs, tarballs) versionado na raiz.
- **Histórico:** registrar cada bloco concluído em `development/historico.md` e remover/marcar o item correspondente neste planejamento.
