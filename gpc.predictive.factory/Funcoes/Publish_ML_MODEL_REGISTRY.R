#' @title Registrar o Modelo Preditivo
#'
#' @usage
#' Publish_ML_MODEL_REGISTRY(
#'   featureGeneration,
#'   targetModel,
#'   dataReferencia,
#'   predictionHorizon
#' )
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Registra o modelo preditivo em `im.ML_MODEL_REGISTRY` com o identificador provisório
#' `0` e o devolve, para uso na gravação do target, dos artefatos e das predições.
#'
#' @details
#' O modelo é identificado pela geração de features de treino, pelo horizonte preditivo e
#' pelo target. Cada execução registra um único modelo, de modo que o identificador
#' provisório `0` é único no catálogo `im`. Antes dos deploys,
#' `AssignIdentifiers_ML_IM()` troca o provisório pelo identificador definitivo da
#' sequence de `dk` em `ML_MODEL_REGISTRY`, `ML_MODEL_TARGET`, `ML_MODEL_ARTIFACT` e
#' `ML_MODEL_PREDICTION`. São gravados também o orquestrador (`TARGETS`) e a linguagem
#' de execução (`R`).
#'
#' A verificação de modelo já processado ocorre antes do `tar_make()`, em
#' `CheckPredictiveModelExists()`, no Oracle Database.
#'
#' As versões dos pacotes usados não são gravadas no registro: elas ficam nos metadados de
#' cada artefato, lidas na execução com `packageVersion()`
#' (`Publish_ML_MODEL_ARTIFACT()`).
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(Publish_ML_MODEL_REGISTRY, prefix = "##", code = FALSE,
#'   narrow = TRUE), "Publish_ML_MODEL_REGISTRY_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(Publish_ML_MODEL_REGISTRY, max_depth = 2,
#'   show_imports = "packages", lines = FALSE), "Publish_ML_MODEL_REGISTRY_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto e revista na versão 0.2.0 (gravação em
#' `im` com identificador provisório), em estágio homologado.
#'
#' @section Efeitos Colaterais:
#' - substitui o registro provisório em `im.ML_MODEL_REGISTRY`.
#'
#' @param featureGeneration Inteiro com `ID_ML_FEATURE_GENERATION` da geração de treino.
#' @param targetModel Nome do target, em maiúsculas (por exemplo,
#'   `"OF_INFLOW_AUTHORISED"`).
#' @param dataReferencia Data de referência da execução, informada a `RunPipeline()`.
#' @param predictionHorizon Inteiro com o horizonte preditivo, em meses.
#'
#' @returns Inteiro `0L`, identificador provisório de `ID_ML_MODEL_REGISTRY`.
#'
#' @family Publicação do Modelo
#'
#' @seealso \code{\link{CheckPredictiveModelExists}},
#'   \code{\link{AssignIdentifiers_ML_IM}}, \code{\link{Publish_ML_MODEL_ARTIFACT}},
#'   \code{\link{BuildPipelinePublication}}
#'
#' @references
#' Board of Governors of the Federal Reserve System et al. (2026). SR 26-2: Guidance on
#' Model Risk Management.
#' \url{https://www.federalreserve.gov/supervisionreg/srletters/SR2602.htm}
#'
#' @examples
#' \dontrun{
#' Publish_ML_MODEL_REGISTRY(
#'   featureGeneration = featureGenerationTreino,
#'   targetModel = "OF_INFLOW_AUTHORISED",
#'   dataReferencia = as.Date("2026-11-01"),
#'   predictionHorizon = 3L
#' )
#' }
#'
#' @importFrom DBI dbExecute
#' @importFrom lubridate floor_date
#'
#' @export
Publish_ML_MODEL_REGISTRY <- function(
    featureGeneration,
    targetModel,
    dataReferencia,
    predictionHorizon
){
  ## Registro provisorio do modelo
  # Identificador provisorio unico na execucao
  idProvisorio <- 0L
  # Substitui um registro provisorio anterior
  DBI::dbExecute(
    conn = DuckdbConnection(),
    statement = DuckdbBindParams("DELETE FROM im.ML_MODEL_REGISTRY WHERE ID_ML_MODEL_REGISTRY = ?", list(idProvisorio))
  )
  # Grava o registro provisorio do modelo
  DBI::dbExecute(
    conn = DuckdbConnection(),
    statement = DuckdbBindParams("
      INSERT INTO im.ML_MODEL_REGISTRY
        (ID_ML_MODEL_REGISTRY, DATA_REFERENCIA, ID_ML_FEATURE_GENERATION, PREDICTION_HORIZON,
         TARGET_MODEL, ORCHESTRATOR, RUNTIME_LANGUAGE, CREATED_AT)
      VALUES (?, ?, ?, ?, ?, 'TARGETS', 'R', current_timestamp)
    ", list(
      idProvisorio,
      lubridate::floor_date(as.Date(dataReferencia), unit = "month"),
      as.integer(featureGeneration), as.integer(predictionHorizon), toupper(targetModel)
    ))
  )

  ## Retorno
  # Retorna o identificador provisorio do modelo
  return(idProvisorio)
}
####
## Fim
#
