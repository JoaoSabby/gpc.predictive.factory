#' @title Learning Task DESERCAO: Predição de Deserção (Churn)
#'
#' @description
#' Ponto de entrada da learning task `gpc.predictive.desercao`: prepara o ambiente
#' corporativo, carrega as funções da Predictive Factory e executa o pipeline do modelo
#' de predição de deserção (churn) do cliente, indicada por `IND_ATIVO = 'N'` em `POS_KPI_CLIENTE_PF_MES`.
#'
#' @details
#' Etapas:
#'
#' 1. define a pasta da learning task como diretório de trabalho;
#' 1. carrega o ambiente corporativo por `source("../gpc.predictive.factory/_Setup.R")`;
#' 1. carrega as funções da Predictive Factory por
#'     `SourceFuncoesProjeto("gpc.predictive.factory")`;
#' 1. executa `RunPipeline()` com o target, a data de referência e as janelas.
#'
#' A learning task contribui com a função `Generate_TARGET()`, em `Funcoes/`, única
#' parte do pipeline específica do problema. O target desta execução é
#' `DESERCAO`.
#'
#' | Parâmetro | Valor | Significado |
#' |---|---|---|
#' | `dataReferencia` | `"2026-09-01"` | mês de referência, texto `AAAA-MM-01` |
#' | `predictionHorizon` | `3L` | o evento é previsto até o 3º mês seguinte |
#' | `summaryWindow` | `6L` | meses da summary window |
#' | `landmarkWindow` | `36L` | meses da landmark window |
#'
#' @references
#' Brito, J. B. G. et al. (2024). A framework to improve churn prediction performance
#' in retail banking. Financial Innovation, 10, 17.
#' https://doi.org/10.1186/s40854-023-00558-3
#'
#' @md
#'
#' @author
#' {{< include /docs/authors.qmd >}}

####
## Predicao de desercao (churn)
#

#### Setup ####
# Pasta da learning task
setwd(paste0(Sys.getenv("DirProjetos"), "/gpc.predictive.desercao/"))
library(targets)
options(basicPackages = TRUE)
# Ambiente corporativo da Predictive Factory
source("../gpc.predictive.factory/_Setup.R")

# Funcoes da Predictive Factory
SourceFuncoesProjeto("gpc.predictive.factory")

# Ultima data disponivel (alternativa a data fixa)
# dataReferenciaAtual <- DbDataMax("POS_KPI_CLIENTE_PF_MES")

#### Execucao ####
# Executa o pipeline preditivo
RunPipeline(
  targetModel = "DESERCAO", # Nome do target do modelo
  dataReferencia = "2026-09-01", # Data de referencia no formato AAAA-MM-01
  predictionHorizon = 3L, # Horizonte preditivo: evento ate o terceiro mes seguinte
  summaryWindow = 6L, # Meses da summary window (agregacoes)
  landmarkWindow = 36L # Meses da landmark window (historico)
)

####
## Fim
#
