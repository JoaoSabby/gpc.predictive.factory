#' @title Verificar se a Geração de Features já foi Publicada no Oracle
#'
#' @usage
#' CheckFeatureGenerationExists(
#'   tablesInitialized,
#'   dataFeatures,
#'   summaryWindow,
#'   landmarkWindow
#' )
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Indica se a geração de features do contexto (data de referência das features,
#' summary window e landmark window) já está registrada em `ML_FEATURE_GENERATION`
#' no Oracle Database. O resultado alimenta o argumento `featureGenerationProcessed`
#' das lineages, da composição da feature store e da publicação.
#'
#' @details
#' A geração de features é independente da learning task e do modelo: o mesmo
#' contexto serve a qualquer target. Quando o contexto já foi publicado no Oracle, as
#' lineages retornam sem executar e a feature store é lida do DuckDB nativo (`dk`),
#' que espelha o Oracle (`Publish_ML_FEATURE_STORE()`).
#'
#' O teste é feito no Oracle, e não no DuckDB, porque somente o Oracle garante que a
#' geração foi concluída e disponibilizada (`DeployOracle()`); uma geração presente
#' apenas em `dk` pode pertencer a uma execução interrompida antes do deploy.
#'
#' A consulta usa `Db("ML_FEATURE_GENERATION")` (dbplyr sobre a conexão Oracle) e
#' `DbExists()`, que traduz o teste em `EXISTS` sem trazer linhas para o R.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(CheckFeatureGenerationExists, prefix = "##", code = FALSE,
#'   narrow = TRUE), "CheckFeatureGenerationExists_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(CheckFeatureGenerationExists, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "CheckFeatureGenerationExists_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.2.0 do projeto, em substituição a
#' `CheckFeatureStoreExists()`, em estágio homologado.
#'
#' @param tablesInitialized Objeto devolvido pelo node `tablesInitialized`. Não é
#'   usado no corpo da função: estabelece a dependência no grafo do `targets`.
#' @param dataFeatures Data de referência das features (`dataModelFeatures` no
#'   treino, `dataPredictionFeatures` na predição), no primeiro dia do mês.
#' @param summaryWindow Inteiro com a summary window, em meses.
#' @param landmarkWindow Inteiro com a landmark window, em meses.
#'
#' @returns Lógico de comprimento 1: `TRUE` quando o contexto já está publicado no
#'   Oracle.
#'
#' @family Feature Engineering
#'
#' @seealso \code{\link{Publish_ML_FEATURE_GENERATION}},
#'   \code{\link{Publish_ML_FEATURE_STORE}}, \code{\link{BuildPipelineHistoricalData}}
#'
#' @references
#' Brito, J. B. G. et al. (2024). A framework to improve churn prediction performance
#' in retail banking. Financial Innovation, 10, 17.
#' \url{https://doi.org/10.1186/s40854-023-00558-3}
#'
#' @examples
#' \dontrun{
#' CheckFeatureGenerationExists(
#'   tablesInitialized = tablesInitialized,
#'   dataFeatures = as.Date("2026-07-01"),
#'   summaryWindow = 6L,
#'   landmarkWindow = 36L
#' )
#' }
#'
#' @importFrom dplyr filter
#'
#' @export
CheckFeatureGenerationExists <- function(
    tablesInitialized,
    dataFeatures,
    summaryWindow,
    landmarkWindow
){
  ## Consulta a ML_FEATURE_GENERATION no Oracle
  # Verifica se o contexto de features ja foi publicado
  featureGenerationProcessed <- Db("ML_FEATURE_GENERATION", exibirTabela = FALSE) |>
    filter(
      (DATA_REFERENCIA == dataFeatures),
      (SUMMARY_WINDOW  == summaryWindow),
      (LANDMARK_WINDOW == landmarkWindow)
    ) |>
    DbExists()

  ## Retorno
  # Retorna o indicador de processamento
  return(featureGenerationProcessed)
}
####
## Fim
#
