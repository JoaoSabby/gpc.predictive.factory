#' @title Consultar o Modelo para um Cliente pela Macro VW_ML_MODEL
#'
#' @usage
#' DbQuery_VW_ML_MODEL(targetModel, predictionHorizon, dataReferencia, landmarkWindow,
#'   summaryWindow, sequenciaCliente, modelTarget = FALSE, modelPrediction = FALSE,
#'   modelArtifact = FALSE)
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' Consulta no Oracle Database a macro de tabela `VW_ML_MODEL`, que junta o registro do
#' modelo, o target e a predição de um cliente e os artefatos do modelo, e devolve o
#' resultado em um tibble. Os filtros vão como bind variables.
#'
#' @details
#' O registro do modelo (`ID_ML_MODEL_REGISTRY` a `CREATED_AT`) vem sempre, e a
#' identificação do registro do cliente (`ORIGEM`, `ID_ML_FEATURE_GENERATION_CLIENTE`,
#' `DATA_REFERENCIA_CLIENTE`, `SEQUENCIA_CLIENTE`) vem sempre que não for só o bloco
#' de artefatos. Os blocos de informação,
#' desligados por padrão, acrescentam colunas:
#'
#' | Bloco | Colunas |
#' |---|---|
#' | `modelTarget` | `EVENT_DATE`, `RESAMPLE_SPLIT`, `RESAMPLE_WEIGHT`, `TARGET_VALUE`, `TARGET_CLASS` |
#' | `modelPrediction` | `PREDICTION_VALUE`, `PREDICTION_CLASS`, `PREDICTION_DETAILS` |
#' | `modelArtifact` | `ID_ML_LIBRARY_ARTIFACT`, `ARTIFACT_OBJECT`, `ARTIFACT_DOMAIN`, `ARTIFACT_FORMAT`, `ARTIFACT_STORAGE`, `CONTENT_HASH256`, `CONTENT_METADATA`, `CONTENT_TEXT`, `CONTENT_JSON`, `CONTENT_RAW_BYTES`, `CONTENT_RAW_COMPRESS_BYTES` |
#'
#' `modelTarget` e `modelPrediction` também filtram as linhas pela `ORIGEM`; sem nenhum
#' dos dois, vêm as duas origens. O artefato abre uma linha por `ARTIFACT_OBJECT`:
#' `modelArtifact = TRUE` traz todos, e um vetor de nomes traz só esses objetos (os nomes
#' vão como bind variables). Com só o bloco de artefatos, cada objeto sai uma vez, sem
#' o cliente, porque o artefato é do modelo. Sem artefatos, as linhas repetidas por
#' artefato são removidas com `DISTINCT`.
#'
#' `dataReferencia` é a data da geração de features do treino. A data vai como texto
#' `AAAA-MM-DD` e é convertida no SQL por `TO_DATE`, ainda como bind variable, para não
#' depender do fuso da sessão do R e do Oracle. A macro é criada por
#' `DeployOracle()` (template `oracle_create_function_VW_ML_MODEL.sql.template`).
#'
#' @section Funções Chamadas:
#' ```{mermaid}
#' flowchart LR
#'   DbQuery_VW_ML_MODEL --> ConexaoDB
#'   DbQuery_VW_ML_MODEL --> dbGetQuery
#' ```
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(DbQuery_VW_ML_MODEL, code = FALSE),
#'   "DbQuery_VW_ML_MODEL_fluxo")`
#'
#' @param targetModel Vetor de caracteres de comprimento 1 com o target do modelo.
#' @param predictionHorizon Inteiro de comprimento 1 com o horizonte de predição.
#' @param dataReferencia `Date` de comprimento 1 com a data da geração de treino.
#' @param landmarkWindow Inteiro de comprimento 1 com a janela de histórico da geração.
#' @param summaryWindow Inteiro de comprimento 1 com a janela de agregação da geração.
#' @param sequenciaCliente Inteiro de comprimento 1 com o cliente.
#' @param modelTarget Lógico: traz o target do cliente (padrão: `FALSE`).
#' @param modelPrediction Lógico: traz a predição do cliente (padrão: `FALSE`).
#' @param modelArtifact `FALSE` (padrão), `TRUE` para todos os artefatos ou vetor de
#'   caracteres com os `ARTIFACT_OBJECT` desejados.
#'
#' @returns Tibble com uma linha por registro do cliente (e por artefato, quando pedido).
#'
#' @examples
#' \dontrun{
#' modelo <- DbQuery_VW_ML_MODEL(
#'   targetModel = "OF_INFLOW",
#'   predictionHorizon = 3L,
#'   dataReferencia = as.Date("2026-08-01"),
#'   landmarkWindow = 12L,
#'   summaryWindow = 3L,
#'   sequenciaCliente = 12345L,
#'   modelPrediction = TRUE,
#'   modelArtifact = "LOG_PIPELINE_ENVIRONMENT"
#' )
#' }
#'
#' @seealso \code{\link{DbQuery_VW_ML_FEATURE}}, \code{\link{DbQuery_VW_ML_FEATURE_LINEAGE}}
#'
#' @references
#' Oracle. Database PL/SQL Language Reference 19c: SQL_MACRO Clause.
#' \url{https://docs.oracle.com/en/database/oracle/oracle-database/19/lnpls/SQL_MACRO-clause.html}
#'
#' @importFrom DBI dbGetQuery
#'
#' @export
DbQuery_VW_ML_MODEL <- function(targetModel, predictionHorizon, dataReferencia,
  landmarkWindow, summaryWindow, sequenciaCliente, modelTarget = FALSE,
  modelPrediction = FALSE, modelArtifact = FALSE){

  ## Validacao
  # Cada filtro deve ter um unico valor
  filtros <- list(
    targetModel, predictionHorizon, dataReferencia, landmarkWindow, summaryWindow,
    sequenciaCliente
  )
  isFiltroUnico <- all(lengths(filtros) == 1L) && !anyNA(unlist(filtros))

  # Target e predicao devem ser TRUE ou FALSE
  isBlocoLogico <- rlang::is_bool(modelTarget) && rlang::is_bool(modelPrediction)

  # Artefato deve ser TRUE, FALSE ou nomes de objetos sem NA
  isArtefatoValido <- rlang::is_bool(modelArtifact) ||
    (is.character(modelArtifact) && length(modelArtifact) > 0L && !anyNA(modelArtifact))

  # Interrompe quando algum filtro nao tem valor unico
  if(!isFiltroUnico){
    cli::cli_abort("Os filtros da VW_ML_MODEL devem ter um único valor, sem NA.")
  }

  # Interrompe quando target ou predicao nao e TRUE ou FALSE
  if(!isBlocoLogico){
    cli::cli_abort("modelTarget e modelPrediction devem ser TRUE ou FALSE.")
  }

  # Interrompe quando o artefato tem valor invalido
  if(!isArtefatoValido){
    cli::cli_abort("modelArtifact deve ser TRUE, FALSE ou nomes de ARTIFACT_OBJECT.")
  }

  ## Colunas
  # Colunas do registro do modelo
  colunas <- c(
    "ID_ML_MODEL_REGISTRY", "ID_ML_FEATURE_GENERATION", "DATA_REFERENCIA",
    "LANDMARK_WINDOW", "SUMMARY_WINDOW", "PREDICTION_HORIZON", "TARGET_MODEL",
    "ORCHESTRATOR", "RUNTIME_LANGUAGE", "CREATED_AT"
  )

  # Artefato ligado por TRUE ou por nomes de objetos
  isArtefatoLigado <- !isFALSE(modelArtifact)

  # So artefatos: o artefato e do modelo, entao cada objeto sai uma vez, sem o cliente
  isApenasArtefato <- isArtefatoLigado && !modelTarget && !modelPrediction

  # Identificacao do registro do cliente, exceto quando so ha artefatos
  if(!isApenasArtefato){
    colunas <- c(
      colunas, "ORIGEM", "ID_ML_FEATURE_GENERATION_CLIENTE", "DATA_REFERENCIA_CLIENTE",
      "SEQUENCIA_CLIENTE"
    )
  }

  # Colunas de cada bloco de informacao
  colunasBlocos <- list(
    modelTarget = c(
      "EVENT_DATE", "RESAMPLE_SPLIT", "RESAMPLE_WEIGHT", "TARGET_VALUE", "TARGET_CLASS"
    ),
    modelPrediction = c("PREDICTION_VALUE", "PREDICTION_CLASS", "PREDICTION_DETAILS"),
    modelArtifact = c(
      "ID_ML_LIBRARY_ARTIFACT", "ARTIFACT_OBJECT", "ARTIFACT_DOMAIN", "ARTIFACT_FORMAT",
      "ARTIFACT_STORAGE", "CONTENT_HASH256", "CONTENT_METADATA", "CONTENT_TEXT",
      "CONTENT_JSON", "CONTENT_RAW_BYTES", "CONTENT_RAW_COMPRESS_BYTES"
    )
  )

  # Blocos ligados e suas colunas apos as do registro
  blocos <- names(colunasBlocos)[c(modelTarget, modelPrediction, isArtefatoLigado)]
  colunas <- c(colunas, unlist(colunasBlocos[blocos], use.names = FALSE))
  listaColunas <- paste(colunas, collapse = ", ")

  ## Filtros
  # Origens pedidas; sem target nem predicao, as duas
  origens <- c("TARGET", "PREDICTION")[c(modelTarget, modelPrediction)]
  if(length(origens) == 0L){
    origens <- c("TARGET", "PREDICTION")
  }

  # Valores das bind variables, na ordem dos marcadores
  valores <- list(
    targetModel = as.character(targetModel),
    predictionHorizon = as.integer(predictionHorizon),
    dataReferencia = as.character(as.Date(dataReferencia)),
    landmarkWindow = as.integer(landmarkWindow),
    summaryWindow = as.integer(summaryWindow),
    sequenciaCliente = as.integer(sequenciaCliente),
    origem1 = origens[1L],
    origem2 = origens[length(origens)]
  )

  # Sem artefatos, as linhas repetidas por artefato saem com DISTINCT
  distinto <- "DISTINCT "
  filtroArtefato <- ""
  ordemArtefato <- ""

  # Com artefatos, sem DISTINCT (colunas CLOB) e com ordem pelo objeto
  if(isArtefatoLigado){
    distinto <- ""
    ordemArtefato <- ", ARTIFACT_OBJECT"
  }

  # Com nomes de objetos, filtra os artefatos por bind variables
  if(is.character(modelArtifact)){
    nomesObjetos <- paste0("artifactObject", seq_along(modelArtifact))
    valores[nomesObjetos] <- as.list(modelArtifact)
    marcadores <- paste0(":", 8L + seq_along(modelArtifact), collapse = ", ")
    filtroArtefato <- glue::glue(" AND ARTIFACT_OBJECT IN ({marcadores})")
  }

  ## Consulta
  # Macro filtrada pela origem e pelos objetos, com os filtros como binds posicionais
  fonte <- glue::glue(
    "VW_ML_MODEL(:1, :2, TO_DATE(:3, 'YYYY-MM-DD'), :4, :5, :6) v ",
    "WHERE ORIGEM IN (:7, :8){filtroArtefato}"
  )

  # Consulta com uma linha por registro do cliente (e por artefato, quando pedido)
  consulta <- glue::glue(
    "SELECT {distinto}{listaColunas} FROM {fonte} ",
    "ORDER BY ORIGEM DESC, DATA_REFERENCIA_CLIENTE{ordemArtefato}"
  )

  # So artefatos: a primeira linha de cada objeto, qualquer que seja a origem
  if(isApenasArtefato){
    consulta <- glue::glue(
      "SELECT {listaColunas} FROM (",
      "SELECT v.*, ROW_NUMBER() OVER (PARTITION BY ARTIFACT_OBJECT ORDER BY ORIGEM) AS NR ",
      "FROM {fonte}) WHERE NR = 1 ORDER BY ARTIFACT_OBJECT"
    )
  }

  # Executa a consulta
  modelo <- DBI::dbGetQuery(
    conn = ConexaoDB(),
    statement = consulta,
    data = tibble::as_tibble(valores)
  ) |>
    tibble::as_tibble()

  ## Retorno
  # Registros do cliente no modelo
  return(modelo)
}
####
## Fim
#
