# Planejamento — heimdall

Somente o que vem a seguir. O pacote R **heimdall** (UFCIRJ, lab DAL — *Drift Adaptable Models*)
é a base de detecção de *concept drift* e adaptação de modelos do ecossistema DAL; o port Python
público é `dalheimdall`, que espelha suas classes e funções (ver
`../../dalheimdall/develop/parity.md`). Ao concluir um passo, registrar no histórico e
atualizar este arquivo.

**Estado de partida:** `heimdall` **1.5.727** (em `origin/main`), com `UFCIRJ` como instituição.
Serve de **lado de referência** da paridade R↔Python que o `dalheimdall` está construindo.

## Pendente

- **Paridade R↔Python (Fase E):** o `heimdall` é o lado de referência da suíte de paridade que o
  `dalheimdall` monta do zero — referências geradas contra o checkout do R via
  `pkgload::load_all("c:/Git/dal/heimdall")`, conforme
  `../../pydaltoolbox/develop/parity.md` (§11) e `../../dalheimdall/develop/parity.md`.
  Concluir o rollout às famílias restantes (janelas grandes / famílias diferidas), sempre casando
  correções nos dois lados.
- **Submissão ao CRAN** (Eduardo faz): `heimdall 1.5.727`, com vignettes; `R CMD check --as-cran`
  limpo (apenas NOTE de prazo de submissão).

## Regras permanentes

- "Reference não é verdade": paridade é concordância **depois dos dois certos**. Bug em qualquer
  lado (R ou Python) → localizar nos dois; pedir confirmação antes de corrigir o R.
- Documentação justa: teoria + `@references` ao paper/autor original por detector; sem alfinetadas
  na doc — remoção de dependência vai na mensagem de commit.
- Contrato uniforme preservado nos dois lados (`fit`/`update_state`/`reset_state`; `drifted`
  sticky; `drifter_output` por observação; adaptação via `drift_workflow`/`adp_*`).
- Mesma entrada/seed nos dois lados; tolerância ligada ao mecanismo (exato quando há porte fiel).
- Trabalhar em `main`, sem branches órfãs.
- `devtools::document()` regenera `NAMESPACE`/`man`; rodar R de arquivo `.R` via `Rscript --vanilla`.
- Instalação a partir do GitHub pelo padrão `pak` (`pak::pak("cefet-rj-dal/heimdall")`).
- **Autoridade de documentação e paridade:** a documentação normativa de paridade
  (`../../pydaltoolbox/develop/parity.md` + `../../dalheimdall/develop/parity.md`) e de
  documentação/auditoria (`../../dalheimdall/develop/documentation_authority.md`) é governada pela
  versão em Python.
- **Versionamento conduzido pelo Python (Boeing):** o pacote Python (`dalheimdall`) lidera a
  sequência Boeing (sempre ao menos uma sequência à frente do R, salvo quando já adiante). A cada
  atualização do R no CRAN, a versão R sobe para igualar a versão Python vigente; o próximo avanço
  volta a iniciar no Python.
- Não publicar no CRAN, commitar ou fazer push sem autorização explícita do Eduardo.
