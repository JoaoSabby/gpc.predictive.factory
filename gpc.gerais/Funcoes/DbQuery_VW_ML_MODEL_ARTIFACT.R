#' @title Consultar um Artefato JSON do Modelo Aberto em Colunas
#'
#' @usage
#' DbQuery_VW_ML_MODEL_ARTIFACT(artifactObject, targetModel, predictionHorizon,
#'   dataReferencia, landmarkWindow, summaryWindow)
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' Consulta no Oracle Database a macro de tabela `VW_ML_MODEL_ARTIFACT_<ARTIFACT_OBJECT>`
#' de um artefato JSON do modelo e devolve um tibble com o `CONTENT_JSON` aberto em
#' colunas. Os filtros vão como bind variables.
#'
#' @details
#' Há uma macro por artefato gravado em `CONTENT_JSON`, criada por `DeployOracle()`:
#'
#' | `artifactObject` | Uma linha por |
#' |---|---|
#' | `LOG_PIPELINE_ENVIRONMENT` | pacote da sessão e campo do `lscpu` (`NODE_NAME`) |
#' | `LOG_PIPELINE_MANIFEST` | target do pipeline (`tar_manifest()`) |
#' | `LOG_PIPELINE_METADATA` | target ou objeto do store (`tar_meta()`) |
#' | `LOG_PIPELINE_PROGRESS` | target (`tar_progress()`) |
#' | `LOG_NODE_RUN_TELEMETRY` | amostra de telemetria de hardware |
#' | `TUNE_MODEL_XGBOOST_BINARY_LOGISTIC` | candidato do tuning |
#' | `EVALUATE_MODEL_PERFORMANCE_BINARY` | métrica de desempenho |
#' | `EVALUATE_MODEL_FEATURE_IMPORTANCE_XGBOOST` | feature |
#' | `SELECT_FEATURES_FILTER` | feature numérica mantida e feature removida (`NODE_NAME`) |
#'
#' O nome do artefato compõe o nome da macro no texto SQL, por isso ele só é aceito com
#' letras maiúsculas, dígitos e sublinhado e quando a macro existe em `USER_OBJECTS`. O
#' modelo é identificado pela chave natural do registro: target, horizonte de predição e
#' geração de features do treino. A data vai como texto
#' `AAAA-MM-DD` e é convertida no SQL por `TO_DATE`, ainda como bind variable.
#'
#' @section Funções Chamadas:
#' ```{mermaid}
#' flowchart LR
#'   DbQuery_VW_ML_MODEL_ARTIFACT --> ConexaoDB
#'   DbQuery_VW_ML_MODEL_ARTIFACT --> dbGetQuery
#' ```
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(DbQuery_VW_ML_MODEL_ARTIFACT, code = FALSE),
#'   "DbQuery_VW_ML_MODEL_ARTIFACT_fluxo")`
#'
#' @param artifactObject Vetor de caracteres de comprimento 1 com o `ARTIFACT_OBJECT`,
#'   um dos artefatos JSON da tabela acima.
#' @param targetModel Vetor de caracteres de comprimento 1 com o target do modelo.
#' @param predictionHorizon Inteiro de comprimento 1 com o horizonte de predição.
#' @param dataReferencia `Date` de comprimento 1 com a data da geração de treino.
#' @param landmarkWindow Inteiro de comprimento 1 com a janela de histórico da geração.
#' @param summaryWindow Inteiro de comprimento 1 com a janela de agregação da geração.
#'
#' @returns Tibble com o artefato aberto em colunas; zero linhas quando o modelo não tem
#'   o artefato.
#'
#' @author
#' {{< include /docs/authors.qmd >}}
#'
#' @examples
#' \dontrun{
#' importancia <- DbQuery_VW_ML_MODEL_ARTIFACT(
#'   artifactObject = "EVALUATE_MODEL_FEATURE_IMPORTANCE_XGBOOST",
#'   targetModel = "OF_INFLOW",
#'   predictionHorizon = 3L,
#'   dataReferencia = as.Date("2026-08-01"),
#'   landmarkWindow = 12L,
#'   summaryWindow = 3L
#' )
#' }
#'
#' @seealso \code{\link{DbQuery_ML_MODEL}}, \code{\link{DbExtract_ML_MODEL_ARTIFACT}}
#'
#' @references
#' Oracle. Database PL/SQL Language Reference 19c: SQL_MACRO Clause.
#' \url{https://docs.oracle.com/en/database/oracle/oracle-database/19/lnpls/SQL_MACRO-clause.html}
#'
#' @importFrom DBI dbGetQuery
#'
#' @export
DbQuery_VW_ML_MODEL_ARTIFACT <- function(artifactObject, targetModel, predictionHorizon,
  dataReferencia, landmarkWindow, summaryWindow){

  ## Validacao
  # Cada filtro deve ter um unico valor
  filtros <- list(targetModel, predictionHorizon, dataReferencia, landmarkWindow,
    summaryWindow)
  isFiltroUnico <- all(lengths(filtros) == 1L) && !anyNA(unlist(filtros))

  # Interrompe quando algum filtro nao tem valor unico
  if(!isFiltroUnico){
    cli::cli_abort("Os filtros da DbQuery_VW_ML_MODEL_ARTIFACT devem ter valor único, sem NA.")
  }

  # O nome entra no texto SQL: so letras maiusculas, digitos e sublinhado
  isNomeValido <- rlang::is_string(artifactObject) && grepl("^[A-Z0-9_]+$", artifactObject)

  # A macro do artefato existe no banco, consultada com bind variable
  isMacroCriada <- isNomeValido && nrow(DBI::dbGetQuery(
    conn = ConexaoDB(),
    statement = paste(
      "SELECT 1 FROM USER_OBJECTS",
      "WHERE OBJECT_TYPE = 'FUNCTION' AND OBJECT_NAME = :1"
    ),
    data = tibble::tibble(nomeMacro = paste0("VW_ML_MODEL_ARTIFACT_", artifactObject))
  )) == 1L

  # Interrompe quando o artefato nao tem macro
  if(!isMacroCriada){
    cli::cli_abort("O artefato {artifactObject} não tem macro VW_ML_MODEL_ARTIFACT no banco.")
  }

  ## Consulta
  # Consulta a macro do artefato com os filtros como bind variables posicionais
  artefato <- DBI::dbGetQuery(
    conn = ConexaoDB(),
    statement = glue::glue(
      "SELECT * FROM VW_ML_MODEL_ARTIFACT_{artifactObject}",
      "(:1, :2, TO_DATE(:3, 'YYYY-MM-DD'), :4, :5)"
    ),
    data = tibble::tibble(
      targetModel = as.character(targetModel),
      predictionHorizon = as.integer(predictionHorizon),
      dataReferencia = as.character(as.Date(dataReferencia)),
      landmarkWindow = as.integer(landmarkWindow),
      summaryWindow = as.integer(summaryWindow)
    )
  ) |>
    tibble::as_tibble()

  ## Retorno
  # Artefato aberto em colunas
  return(artefato)
}
####
## Fim
#
