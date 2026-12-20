#' @title Registrar a Geração de Features
#'
#' @usage
#' Publish_ML_FEATURE_GENERATION(
#'   dataFeatures,
#'   summaryWindow,
#'   landmarkWindow,
#'   featureGenerationProcessed
#' )
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Devolve o identificador da geração de features do contexto. Quando o contexto já
#' foi publicado, devolve o identificador definitivo do DuckDB nativo (`dk`); caso
#' contrário, registra a geração no DuckDB em memória (`im`) com um identificador
#' provisório e o devolve.
#'
#' @details
#' A geração é identificada pela chave natural `DATA_REFERENCIA`, `LANDMARK_WINDOW`
#' e `SUMMARY_WINDOW`. Uma execução da Predictive Factory registra até duas gerações:
#' a de treino (`dataModelFeatures`) e a de predição (`dataPredictionFeatures`).
#'
#' Identificador provisório: como as duas gerações convivem em `im`, o identificador
#' provisório é o negativo do mês de referência no formato `AAAAMM`
#' (ex.: `-202607`), o que o torna único na execução e distinguível dos
#' identificadores definitivos, sempre positivos. `AssignIdentifiers_ML_IM()` troca o
#' provisório pelo valor da sequence de `dk` antes dos deploys.
#'
#' O `LINEAGE_CONTRACT` da geração lista as lineages registradas no ambiente
#' (`GenerateFeatureLineage_IM_ML_*`), a data de referência e as janelas.
#'
#' | `featureGenerationProcessed` | Origem do identificador | Gravação |
#' |---|---|---|
#' | `TRUE` | `dk.ML_FEATURE_GENERATION` (definitivo) | nenhuma |
#' | `FALSE` | provisório (`-AAAAMM`) | `im.ML_FEATURE_GENERATION` |
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(Publish_ML_FEATURE_GENERATION, prefix = "##", code = FALSE,
#'   narrow = TRUE), "Publish_ML_FEATURE_GENERATION_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(Publish_ML_FEATURE_GENERATION, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "Publish_ML_FEATURE_GENERATION_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto e revista na versão 0.2.0 (gravação
#' em `im` com identificador provisório), em estágio homologado.
#'
#' @section Efeitos Colaterais:
#' - insere um registro em `im.ML_FEATURE_GENERATION` quando o contexto é novo.
#'
#' @param dataFeatures Data de referência das features, no primeiro dia do mês.
#' @param summaryWindow Inteiro com a summary window, em meses.
#' @param landmarkWindow Inteiro com a landmark window, em meses.
#' @param featureGenerationProcessed Lógico devolvido por
#'   `CheckFeatureGenerationExists()`.
#'
#' @returns Inteiro com `ID_ML_FEATURE_GENERATION`: positivo quando definitivo,
#'   negativo quando provisório.
#'
#' @family Publicação do Modelo
#'
#' @seealso \code{\link{CheckFeatureGenerationExists}},
#'   \code{\link{AssignIdentifiers_ML_IM}}, \code{\link{Publish_ML_FEATURE_LINEAGE}}
#'
#' @references
#' ISO/IEC 11179-3:2023. Information technology: Metadata registries (MDR), Part 3.
#' \url{https://www.iso.org/standard/78915.html}
#'
#' @examples
#' \dontrun{
#' Publish_ML_FEATURE_GENERATION(
#'   dataFeatures = as.Date("2026-07-01"),
#'   summaryWindow = 6L,
#'   landmarkWindow = 36L,
#'   featureGenerationProcessed = FALSE
#' )
#' }
#'
#' @importFrom blob as_blob
#' @importFrom DBI dbExecute dbGetQuery
#' @importFrom glue glue
#' @importFrom jsonlite toJSON
#' @importFrom lubridate floor_date
#'
#' @export
Publish_ML_FEATURE_GENERATION <- function(
    dataFeatures,
    summaryWindow,
    landmarkWindow,
    featureGenerationProcessed
){
  ## Chave da geracao
  # Data de referencia no primeiro dia do mes
  dataGeracao <- lubridate::floor_date(as.Date(dataFeatures), unit = "month")

  ## Contexto ja publicado
  # Retorna o identificador definitivo do DuckDB nativo
  if(isTRUE(featureGenerationProcessed)){
    idGeracao <- DBI::dbGetQuery(
      conn = DuckdbConnection(),
      statement = DuckdbBindParams("
        SELECT ID_ML_FEATURE_GENERATION FROM dk.ML_FEATURE_GENERATION
        WHERE DATA_REFERENCIA = ? AND LANDMARK_WINDOW = ? AND SUMMARY_WINDOW = ?
      ", list(dataGeracao, as.integer(landmarkWindow), as.integer(summaryWindow)))
    )$ID_ML_FEATURE_GENERATION
    if(length(idGeracao) == 0L){
      stop(glue::glue("Geracao de features publicada no Oracle e ausente no DuckDB: {dataGeracao}"), call. = FALSE)
    }
    return(as.integer(idGeracao[1L]))
  }

  ## Contexto novo
  # Identificador provisorio: negativo do mes AAAAMM
  idProvisorio <- -as.integer(lubridate::year(dataGeracao) * 100L + lubridate::month(dataGeracao))
  # Contrato da geracao com as lineages registradas no ambiente
  contratoGeracao <- jsonlite::toJSON(
    x = list(
      data_referencia = as.character(dataGeracao),
      landmark_window = as.integer(landmarkWindow),
      summary_window = as.integer(summaryWindow),
      lineages = sub(
        pattern = "^GenerateFeatureLineage_",
        replacement = "",
        x = ls(pattern = "^GenerateFeatureLineage_IM_ML_", envir = .GlobalEnv)
      )
    ),
    auto_unbox = TRUE
  )
  # Substitui um registro provisorio anterior do mesmo contexto
  DBI::dbExecute(
    conn = DuckdbConnection(),
    statement = DuckdbBindParams("DELETE FROM im.ML_FEATURE_GENERATION WHERE ID_ML_FEATURE_GENERATION = ?", list(idProvisorio))
  )
  # Grava o registro provisorio da geracao
  DBI::dbExecute(
    conn = DuckdbConnection(),
    statement = DuckdbBindParams("
      INSERT INTO im.ML_FEATURE_GENERATION
        (ID_ML_FEATURE_GENERATION, DATA_REFERENCIA, LANDMARK_WINDOW, SUMMARY_WINDOW, LINEAGE_CONTRACT)
      VALUES (?, ?, ?, ?, ?)
    ", list(
      idProvisorio, dataGeracao, as.integer(landmarkWindow), as.integer(summaryWindow),
      blob::as_blob(list(charToRaw(enc2utf8(as.character(contratoGeracao)))))
    ))
  )

  ## Retorno
  # Retorna o identificador provisorio
  return(idProvisorio)
}
####
## Fim
#
