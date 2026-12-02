# Próxima retomada — heimdall

Leia, nesta ordem, antes de agir: `development/planejamento.md` (o que falta),
`development/historico.md` (o que já foi feito), `development/classes.md` (mapa de classes) e
`development/refatoracao-model-manager.md` (desenho da refatoração do model manager).

## Estado base validado

- `heimdall` na versão **1.5.0**, branch `main` (origin atualizado; último commit da refatoração:
  `7c51afe`). REMIND (model manager) incorporado; refatoração **E1–E8 + E6-(i) concluída**.
- O `fit` do `adp_recurrent` é uma **linha de experimento** (AEL): flags viraram classes plugáveis
  (`train_*`, `rare_*`, `rec_*`, `concept_ranker`), base comum `drift_workflow`, referências
  `adapt_*` (baselines) e `recurrent_*` (REMIND-I/E).
- Testes verdes: `test-adp_retrain` 54/54, `test-validation` 20/20. Cada passo da refatoração foi
  validado como **comportamento idêntico** (comparação new × old via `git stash`).
- **Sem aliases** para os nomes antigos (decisão do autor: quebrar logo).

## Prioridade: FECHAR o heimdall antes de tocar no `msc-rodrigo`

Trabalhe as fases de `planejamento.md` nesta ordem:
1. **F1** — `NEWS.md` da 1.5.0 (documentar incorporação + renomeações sem alias + E6 + API de
   referências) e reexecutar `conversor.R` conferindo 0 `## Error`.
2. **F2** — notebook(s) de `adp_recurrent`/`recurrent_incremental` (gestão de conceitos recorrentes),
   que ainda não existem.
3. **F3** — decidir `mt_f1` × `mt_fscore` (D1).
4. **F4** — validação completa + submissão ao CRAN (1.5.0).

E6-(ii) e `adp_retrain` na `trans_pipeline` são evolução futura (não bloqueiam a 1.5.0).

## Como validar (padrão desta refatoração)

- `devtools::load_all()` + `roxygen2::roxygenise()` (regenerar `man/`+`NAMESPACE`).
- e2e do `adp_recurrent` e `test-adp_retrain`/`test-validation` devem permanecer verdes.
- Mudança que *deveria* preservar comportamento: comprovar com comparação new × old (ex.: `git stash`
  do estado anterior) antes de commitar.
- Editar com a ferramenta Edit (nunca `sed -i`, por causa do fim-de-linha/CRLF).

## Repositório irmão (depois do heimdall fechado)

O `msc-rodrigo` consome a API nova e tem seu próprio `development/` (planejamento/historico/nextprompt):
encolher o `config.R` para chamar os construtores de referência e re-rodar os experimentos. **Não
começar antes de fechar o heimdall.**

## Autorização

Sem `git push`, release no GitHub ou submissão ao CRAN sem autorização explícita do autor. Ao concluir
validações locais, apresentar o resumo e aguardar confirmação.
