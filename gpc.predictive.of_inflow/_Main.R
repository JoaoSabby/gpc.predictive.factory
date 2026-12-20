#' @title Learning Task OF_INFLOW: Predição do Consentimento de Open Finance de Entrada
#'
#' @description
#' Ponto de entrada da learning task `gpc.predictive.of_inflow`: prepara o ambiente
#' corporativo, carrega as funções da Predictive Factory e executa o pipeline do modelo
#' de predição de entrada de dados de Open Finance (instituições concorrentes para o Banrisul).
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
#' A learning task contribui com `Generate_TARGET()` e `Filter_PREDICTION()`, em `Funcoes/`,
#' as partes do pipeline específicas do problema: o target e a remoção, das predições, de
#' quem já consentiu. O target desta execução é
#' `OF_INFLOW_AUTHORISED` (consentimentos autorizados). O evento é definido em
#' `Update_OF_HIST_PRIMEIRO_CONSENT_INFLOW()`, e não pelo nome do target: outro nome
#' treina o mesmo target.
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
## Predicao do consentimento de Open Finance inflow (concorrentes para o Banrisul)
#

#### Setup ####
# Pasta da learning task
setwd(paste0(Sys.getenv("DirProjetos"), "/gpc.predictive.of_inflow/"))
library(targets)
options(basicPackages = TRUE)
# Ambiente corporativo da Predictive Factory
source("../gpc.predictive.factory/_Setup.R")

# Funcoes da Predictive Factory
SourceFuncoesProjeto("gpc.predictive.factory")

#### Execucao ####
# Executa o pipeline preditivo
RunPipeline(
  targetModel = "OF_INFLOW_AUTHORISED", # Nome do target do modelo
  dataReferencia = "2026-09-01", # Data de referencia no formato AAAA-MM-01
  predictionHorizon = 3L, # Horizonte preditivo: evento ate o terceiro mes seguinte
  summaryWindow = 6L, # Meses da summary window (agregacoes)
  landmarkWindow = 36L # Meses da landmark window (historico)
)

####
## Fim
#
