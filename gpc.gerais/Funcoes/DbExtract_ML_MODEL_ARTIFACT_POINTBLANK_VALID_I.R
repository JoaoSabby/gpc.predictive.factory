#' @title Extrair o Artefato POINTBLANK_VALID_I do Modelo
#'
#' @usage
#' DbExtract_ML_MODEL_ARTIFACT_POINTBLANK_VALID_I(
#'   targetModel, predictionHorizon, dataReferencia, landmarkWindow, summaryWindow
#' )
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' Atalho de `DbExtract_ML_MODEL_ARTIFACT()` para o artefato `POINTBLANK_VALID_I`
#' (relatório de conformidade do pointblank em HTML, armazenamento `TEXT`). Os filtros vão
#' como bind variables.
#'
#' @section Funções Chamadas:
#' ```{mermaid}
#' flowchart LR
#'   A["DbExtract_ML_MODEL_ARTIFACT_POINTBLANK_VALID_I"]
#'   A --> DbExtract_ML_MODEL_ARTIFACT
#' ```
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(
#'   DbExtract_ML_MODEL_ARTIFACT_POINTBLANK_VALID_I,
#'   code = FALSE), "DbExtract_ML_MODEL_ARTIFACT_POINTBLANK_VALID_I_fluxo")`
#'
#' @param targetModel Vetor de caracteres de comprimento 1 com o target do modelo.
#' @param predictionHorizon Inteiro de comprimento 1 com o horizonte de predição.
#' @param dataReferencia `Date` de comprimento 1 com a data da geração de treino.
#' @param landmarkWindow Inteiro de comprimento 1 com a janela de histórico da geração.
#' @param summaryWindow Inteiro de comprimento 1 com a janela de agregação da geração.
#'
#' @returns `character` de comprimento 1 com o HTML, em UTF-8, ou `NULL` sem artefato.
#'
#' @author
#' {{< include /docs/authors.qmd >}}
#'
#' @examples
#' \dontrun{
#' artefato <- DbExtract_ML_MODEL_ARTIFACT_POINTBLANK_VALID_I(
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
DbExtract_ML_MODEL_ARTIFACT_POINTBLANK_VALID_I <- function(
  targetModel, predictionHorizon, dataReferencia, landmarkWindow, summaryWindow
){

  ## Extracao
  # Conteudo do artefato POINTBLANK_VALID_I
  conteudo <- DbExtract_ML_MODEL_ARTIFACT(
    artifactObject = "POINTBLANK_VALID_I",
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
