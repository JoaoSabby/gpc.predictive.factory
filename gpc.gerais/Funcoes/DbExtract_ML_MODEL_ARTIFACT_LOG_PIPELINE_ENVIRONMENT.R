#' @title Extrair o Artefato LOG_PIPELINE_ENVIRONMENT do Modelo
#'
#' @usage
#' DbExtract_ML_MODEL_ARTIFACT_LOG_PIPELINE_ENVIRONMENT(
#'   targetModel, predictionHorizon, dataReferencia, landmarkWindow, summaryWindow
#' )
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' Atalho de `DbExtract_ML_MODEL_ARTIFACT()` para o artefato `LOG_PIPELINE_ENVIRONMENT`
#' (ambiente da execução do pipeline, armazenamento `JSON`). Os filtros vão como bind
#' variables.
#'
#' @section Funções Chamadas:
#' ```{mermaid}
#' flowchart LR
#'   A["DbExtract_ML_MODEL_ARTIFACT_LOG_PIPELINE_ENVIRONMENT"]
#'   A --> DbExtract_ML_MODEL_ARTIFACT
#' ```
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(
#'   DbExtract_ML_MODEL_ARTIFACT_LOG_PIPELINE_ENVIRONMENT,
#'   code = FALSE), "DbExtract_ML_MODEL_ARTIFACT_LOG_PIPELINE_ENVIRONMENT_fluxo")`
#'
#' @param targetModel Vetor de caracteres de comprimento 1 com o target do modelo.
#' @param predictionHorizon Inteiro de comprimento 1 com o horizonte de predição.
#' @param dataReferencia `Date` de comprimento 1 com a data da geração de treino.
#' @param landmarkWindow Inteiro de comprimento 1 com a janela de histórico da geração.
#' @param summaryWindow Inteiro de comprimento 1 com a janela de agregação da geração.
#'
#' @returns `character` de comprimento 1 com o JSON, em UTF-8, ou `NULL` sem artefato.
#'
#' @author
#' {{< include /docs/authors.qmd >}}
#'
#' @examples
#' \dontrun{
#' artefato <- DbExtract_ML_MODEL_ARTIFACT_LOG_PIPELINE_ENVIRONMENT(
#'   targetModel = "OF_INFLOW",
#'   predictionHorizon = 3L,
#'   dataReferencia = as.Date("2026-08-01"),
#'   landmarkWindow = 12L,
#'   summaryWindow = 3L
#' )
#' }
#'
#' @seealso \code{\link{DbExtract_ML_MODEL_ARTIFACT}}
#'
#' @export
DbExtract_ML_MODEL_ARTIFACT_LOG_PIPELINE_ENVIRONMENT <- function(
  targetModel, predictionHorizon, dataReferencia, landmarkWindow, summaryWindow
){

  ## Extracao
  # Conteudo do artefato LOG_PIPELINE_ENVIRONMENT
  conteudo <- DbExtract_ML_MODEL_ARTIFACT(
    artifactObject = "LOG_PIPELINE_ENVIRONMENT",
    targetModel = targetModel,
    predictionHorizon = predictionHorizon,
    dataReferencia = dataReferencia,
    landmarkWindow = landmarkWindow,
    summaryWindow = summaryWindow
  )

  ## Retorno
  # Conteudo do artefato
  return(conteudo)
}
####
## Fim
#
