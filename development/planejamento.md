# Planejamento — heimdall (fechar a 1.5.0)

Documento vivo: **somente o que falta**. O concluído vai para `development/historico.md`; o mapa de
classes está em `development/classes.md`; o desenho da refatoração, em
`development/refatoracao-model-manager.md`; o contexto de retomada, em `development/nextprompt.md`.

**Estado atual:** `main`, versão `1.5.0`. REMIND incorporado; refatoração E1–E8 + E6-(i) concluída
(ver histórico). Testes verdes (`test-adp_retrain` 54/54, `test-validation` 20/20). Prioridade do
autor: **fechar o heimdall primeiro** (antes de mexer no `msc-rodrigo`).

---

## ~~F1 — Reconciliar a documentação com a API nova~~ (CONCLUÍDA — ver historico.md)

`NEWS.md` 1.5.0 escrito e coerência dos docs executáveis verificada por varredura estática. Resta apenas
o **re-render completo via `conversor.R`** (backend Python p/ `dfr_aedd`) — passou para a F4 (dev container).

## ~~F2 — Exemplos/notebooks da API de model manager~~ (CONCLUÍDA — ver historico.md)

Criado `notebooks/examples/3_concept_management/recurrent_concepts.Rmd` (REMIND-I via
`recurrent_incremental()` × baseline `adapt_incremental()`, evidenciando o reuso de conceitos) e
registrada a pasta no índice `notebooks/examples/Readme.Rmd`. Código validado via `load_all` (mostra o
reuso: id de conceito volta ao reaparecer o regime). **Render para `.md` fica para a F4** (conversor
completo, com o pacote 1.5.0 instalado).

## ~~F3 — Decisão D1: `mt_f1` × `mt_fscore`~~ (RESOLVIDA — MANTER `mt_f1`; ver historico.md)

Análise concluiu que **não** são o mesmo (só o valor coincide quando definido; o contrato de borda
difere) e que `mt_f1` deve ser **mantido**: os seletores ERR/HYB do REMIND dependem de penalizar (0) um
conceito que erra tudo havendo positivos, onde `mt_fscore` devolveria `NA` (pular). Docstring do `mt_f1`
corrigido para registrar a distinção.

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
