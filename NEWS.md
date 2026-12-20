# Predictive Factory (em desenvolvimento)

- README com três diagramas em `gpc.predictive.factory/diagramas/`: o processo do pipeline
  `targets` (SVG animado, do `pipelineBegin` ao `pipelineFinish`), o fluxo dos dados e o
  modelo ER das tabelas `ML_*`.

# Predictive Factory 1.0.0

## Reorganização do repositório

- As pastas `gpc.gerais`, `gpc.templates`, `gpc.predictive.factory`,
  `gpc.predictive.desercao`, `gpc.predictive.of_inflow` e `gpc.predictive.of_outflow`
  saem de `ufrgs/` e passam para a raiz do repositório, como no servidor.
- O Technical Guide (livro Quarto, scripts de build, site renderizado e PDF) passa para
  `gpc.predictive.factory/docs/`. Os comandos de build são executados a partir dessa pasta,
  e o projeto padrão (`PF_PROJETO`) passa a ser `..`.
- O `model_card.yaml` de cada learning task passa para a subpasta `Sources/`;
  `PublishVetiverModelCard()` lê `<learning task>/Sources/model_card.yaml`.
- `ufrgs/RELATORIO_REVISAO_OF_INFLOW.md` passa para `gpc.predictive.of_inflow/`.
- O GitLab Pages publica `gpc.predictive.factory/docs/_technical_guide`.

## Atualização no servidor

- Mover o `model_card.yaml` de cada learning task para `Sources/`.
- Executar `build.R` em `gpc.predictive.factory/docs` para gerar o site e o diagrama
  `ufrgs-tree` (`bash scripts/diagramas.sh`) com os textos novos.

# Predictive Factory 0.9.9

- Versão anterior à reorganização (tag `v0.9.9`).
