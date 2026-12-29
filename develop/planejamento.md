# Planejamento — heimdall (fechar a 1.5.757)

Documento vivo: **somente o que falta**. O concluído vai para `develop/historico.md`; o mapa de
classes está em `develop/classes.md`; o desenho da refatoração, em
`develop/refatoracao-model-manager.md`.

**Estado atual:** `main`, versão `1.5.757` (alinhada ao `dalheimdall 1.5.757`). REMIND incorporado;
refatoração E1–E8 + E6-(i) e Fase E de paridade R↔Python concluídas (ver histórico). Testes verdes
(`test-adp_retrain` 54/54, `test-validation` 20/20). Prioridade do autor: **fechar o heimdall
primeiro** (antes de mexer no `msc-rodrigo`).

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

## ~~F3 — Decisão D1: `mt_f1` × `mt_fscore`~~ (RESOLVIDA — UMA métrica: `mt_fscore`; ver historico.md)

Decisão do autor: ter **uma só** métrica de F, com o comportamento do Rodrigo (pontuar 0, não `NA`,
quando erra tudo havendo positivo — o que faz sentido em seleção de modelos). `mt_fscore` reimplementada
por contagens (F-beta para qualquer beta) e `mt_f1` **removido** (fundido nela). Comportamento validado
(test-metrics 35/0/0; casos de borda 0/0/NA; suporte a fator mantido).

## F4 — Validação completa e submissão ao CRAN (1.5.0)

Objetivo: 0 errors, 0 warnings, 0 notes. **Local concluído; falta só o que depende do ambiente de
submissão (autor).**
- [x] `R CMD check --as-cran` (local, Windows, R 4.5.0) → **0 errors, 0 warnings, 0 notes** (o tarball
  exclui `check_run.log`/`cran-comments.md`; a WARNING e as NOTES do 1º run foram corrigidas — ver historico).
- [x] `urlchecker::url_check()` → 0 URLs inválidas (URL movida de `dfr_studd` corrigida).
- [x] `cran-comments.md` criado (template; já no `.Rbuildignore`).
- [ ] `spelling::spell_check_package()` — `spelling` não instalado no ambiente local; rodar na submissão
  (o CRAN faz a sua verificação de ortografia).
- [ ] `lintr` 0 lints — há ~140 lints de **estilo pré-existente** (detectores + arquivos REMIND;
  `object_name` TP/FP/X/y, trailing whitespace, `;`) além de 659 falsos positivos `object_usage` quando o
  pacote não está instalado. **Não é gate do CRAN.** Resolver com um `styler::style_pkg()` dedicado.
- [ ] (autor) `win-builder` (`check_win_devel`/`check_win_release`) e `mac-builder` (`check_mac_release`).
- [ ] (autor) Workflows verdes no GitHub Actions.
- [ ] (autor) Submeter ao CRAN; após publicação, tag/release `v1.5.0` e validar `gh-pages`.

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
