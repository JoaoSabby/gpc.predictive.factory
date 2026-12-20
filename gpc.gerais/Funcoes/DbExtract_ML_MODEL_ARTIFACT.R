#' @title Extrair o Conteúdo de um Artefato do Modelo
#'
#' @usage
#' DbExtract_ML_MODEL_ARTIFACT(artifactObject, targetModel, predictionHorizon,
#'   dataReferencia, landmarkWindow, summaryWindow)
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' Lê no Oracle Database o conteúdo de um artefato (`ML_MODEL_ARTIFACT`) de um modelo e o
#' devolve no R como texto ou bytes, conforme o armazenamento do tipo de artefato na
#' `ML_LIBRARY_ARTIFACT`. Os filtros vão como bind variables.
#'
#' @details
#' O modelo é identificado pela chave natural do registro: target, horizonte de predição
#' e geração de features do treino (`DATA_REFERENCIA`, `LANDMARK_WINDOW`,
#' `SUMMARY_WINDOW`). A consulta está no template
#' `oracle_select_ML_MODEL_ARTIFACT.sql.template`.
#'
#' | `ARTIFACT_STORAGE` | Retorno |
#' |---|---|
#' | `TEXT`, `JSON` | `character` de comprimento 1, em UTF-8 |
#' | `RAW`, `RAW_COMPRESS` | `raw`, com os bytes gravados (a compressão do `RAW_COMPRESS` é do SecureFile, transparente na leitura) |
#'
#' Sem artefato para o objeto e o modelo, devolve `NULL`. A data vai como texto
#' `AAAA-MM-DD` e é convertida no SQL por `TO_DATE`, ainda como bind variable.
#'
#' @section Funções Chamadas:
#' ```{mermaid}
#' flowchart LR
#'   DbExtract_ML_MODEL_ARTIFACT --> TemplateRead
#'   DbExtract_ML_MODEL_ARTIFACT --> ConexaoDB
#'   DbExtract_ML_MODEL_ARTIFACT --> dbGetQuery
#' ```
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(DbExtract_ML_MODEL_ARTIFACT, code = FALSE),
#'   "DbExtract_ML_MODEL_ARTIFACT_fluxo")`
#'
#' @param artifactObject Vetor de caracteres de comprimento 1 com o `ARTIFACT_OBJECT`.
#' @param targetModel Vetor de caracteres de comprimento 1 com o target do modelo.
#' @param predictionHorizon Inteiro de comprimento 1 com o horizonte de predição.
#' @param dataReferencia `Date` de comprimento 1 com a data da geração de treino.
#' @param landmarkWindow Inteiro de comprimento 1 com a janela de histórico da geração.
#' @param summaryWindow Inteiro de comprimento 1 com a janela de agregação da geração.
#'
#' @returns `character` (texto e JSON), `raw` (binários) ou `NULL` sem artefato.
#'
#' @author
#' {{< include /docs/authors.qmd >}}
#'
#' @examples
#' \dontrun{
#' modeloJson <- DbExtract_ML_MODEL_ARTIFACT(
#'   artifactObject = "FIT_MODEL_XGBOOST_BINARY_LOGISTIC",
#'   targetModel = "OF_INFLOW",
#'   predictionHorizon = 3L,
#'   dataReferencia = as.Date("2026-08-01"),
#'   landmarkWindow = 12L,
#'   summaryWindow = 3L
#' )
#' }
#'
#' @seealso \code{\link{DbQuery_ML_MODEL}}
#'
#' @references
#' Oracle. Database SecureFiles and Large Objects Developer's Guide 19c.
#' \url{https://docs.oracle.com/en/database/oracle/oracle-database/19/adlob/}
#'
#' @importFrom DBI dbGetQuery
#'
#' @export
DbExtract_ML_MODEL_ARTIFACT <- function(artifactObject, targetModel, predictionHorizon,
  dataReferencia, landmarkWindow, summaryWindow){

  ## Validacao
  # Cada filtro deve ter um unico valor
  filtros <- list(
    artifactObject, targetModel, predictionHorizon, dataReferencia, landmarkWindow,
    summaryWindow
  )
  isFiltroUnico <- all(lengths(filtros) == 1L) && !anyNA(unlist(filtros))

  # Interrompe quando algum filtro nao tem valor unico
  if(!isFiltroUnico){
    cli::cli_abort("Os filtros da DbExtract_ML_MODEL_ARTIFACT devem ter um único valor, sem NA.")
  }

  ## Consulta
  # Le o armazenamento e o conteudo do artefato, com os filtros como binds posicionais
  artefato <- DBI::dbGetQuery(
    conn = ConexaoDB(),
    statement = TemplateRead("oracle_select_ML_MODEL_ARTIFACT.sql"),
    data = tibble::tibble(
      dataReferencia = as.character(as.Date(dataReferencia)),
      landmarkWindow = as.integer(landmarkWindow),
      summaryWindow = as.integer(summaryWindow),
      predictionHorizon = as.integer(predictionHorizon),
      targetModel = as.character(targetModel),
      artifactObject = as.character(artifactObject)
    )
  )

  # Sem artefato para o objeto e o modelo
  if(nrow(artefato) == 0L){
    return(NULL)
  }

  ## Conteudo
  # Bytes gravados no BLOB
  conteudo <- artefato$CONTENT[[1L]]

  # Texto e JSON voltam como texto UTF-8; binarios, como bytes
  isTexto <- artefato$ARTIFACT_STORAGE[1L] %in% c("TEXT", "JSON")
  if(isTexto){
    conteudo <- rawToChar(conteudo)
    Encoding(conteudo) <- "UTF-8"
  }

  ## Retorno
  # Conteudo do artefato
  return(conteudo)
}
####
## Fim
#
