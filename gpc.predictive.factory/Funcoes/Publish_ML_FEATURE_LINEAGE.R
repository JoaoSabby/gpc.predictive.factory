#' @title Registrar a Lineage de uma Feature Lineage
#'
#' @usage
#' Publish_ML_FEATURE_LINEAGE(
#'   lineageName,
#'   lineageSteps,
#'   sufixoTabela,
#'   dataFeatures,
#'   summaryWindow,
#'   landmarkWindow
#' )
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Grava em `im.ML_FEATURE_LINEAGE` o registro de uma lineage da geração de
#' features: o contrato da execução (`LINEAGE_CONTRACT`), a auditoria de cada CTAS
#' executado no Oracle Database (`LINEAGE_CONTENT`), no formato do artefato
#' `GENERATE_FEATURE_LINEAGE`, e o SQL de cada CTAS (`LINEAGE_QUERY`).
#'
#' O SQL fica em coluna própria, com as bind variables no lugar das datas: o texto é o
#' mesmo em todos os meses, e o `DEDUPLICATE` do LOB guarda uma única cópia. A
#' auditoria, que muda a cada carga, guarda o `query_sha256` de cada SQL.
#'
#' @details
#' Cada chamada de `DbCreateTableMemoryFromQuery()` devolve o documento de auditoria
#' de um CTAS (`DbAudit()`). A lineage acumula esses documentos em `lineageSteps`, na
#' ordem de execução, e os entrega a esta função, que monta o conteúdo:
#'
#' ```json
#' {"steps": [ {...auditoria do CTAS 1...}, ..., {...auditoria da tabela final...} ]}
#' ```
#'
#' A tabela final da lineage é sempre o último item de `steps`. O conteúdo valida
#' contra o `payload_schema` do contrato `GENERATE_FEATURE_LINEAGE` (cada item com
#' `tag_id` no padrão `^[A-Z][A-Z0-9_]{0,127}$`).
#'
#' O `LINEAGE_CONTRACT` segue o evento de execução do OpenLineage (`RunEvent`), com a
#' tabela de saída e as facetas do contexto (data de referência e janelas).
#'
#' A geração é localizada em `im.ML_FEATURE_GENERATION` pela chave natural; o
#' identificador é o provisório atribuído por `Publish_ML_FEATURE_GENERATION()`.
#' Um registro anterior da mesma lineage e geração é substituído, o que permite
#' reexecutar o node.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(Publish_ML_FEATURE_LINEAGE, prefix = "##", code = FALSE,
#'   narrow = TRUE), "Publish_ML_FEATURE_LINEAGE_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(Publish_ML_FEATURE_LINEAGE, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "Publish_ML_FEATURE_LINEAGE_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto e revista na versão 0.2.0
#' (`LINEAGE_CONTENT` com a auditoria dos CTAS, gravação em `im`), em estágio
#' homologado.
#'
#' @section Efeitos Colaterais:
#' - substitui o registro da lineage em `im.ML_FEATURE_LINEAGE`.
#'
#' @param lineageName Vetor de caracteres de comprimento 1 com o nome da lineage
#'   (ex.: `"IM_ML_RFM"`).
#' @param lineageSteps Lista com os documentos de auditoria devolvidos por
#'   `DbCreateTableMemoryFromQuery()`, na ordem de execução.
#' @param sufixoTabela Sufixo da tabela final (`"TREINO"` ou `"PREDICAO"`).
#' @param dataFeatures Data de referência das features, no primeiro dia do mês.
#' @param summaryWindow Inteiro com a summary window, em meses.
#' @param landmarkWindow Inteiro com a landmark window, em meses.
#'
#' @returns Vetor de caracteres, invisível, com o nome da lineage.
#'
#' @family Publicação do Modelo
#'
#' @seealso \code{\link{DbCreateTableMemoryFromQuery}}, \code{\link{DbAudit}},
#'   \code{\link{Publish_ML_FEATURE_GENERATION}}
#'
#' @references
#' OpenLineage. Object Model and RunEvent specification 2.0.2.
#' \url{https://openlineage.io/spec/2-0-2/OpenLineage.json}
#'
#' @examples
#' \dontrun{
#' Publish_ML_FEATURE_LINEAGE(
#'   lineageName = "IM_ML_RFM",
#'   lineageSteps = lineageSteps,
#'   sufixoTabela = "TREINO",
#'   dataFeatures = as.Date("2026-07-01"),
#'   summaryWindow = 6L,
#'   landmarkWindow = 36L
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
Publish_ML_FEATURE_LINEAGE <- function(
    lineageName,
    lineageSteps,
    sufixoTabela,
    dataFeatures,
    summaryWindow,
    landmarkWindow
){
  ## Localizacao da geracao
  # Busca o identificador provisorio da geracao em im
  dataGeracao <- lubridate::floor_date(as.Date(dataFeatures), unit = "month")
  idGeracao <- DBI::dbGetQuery(
    conn = DuckdbConnection(),
    statement = DuckdbBindParams("
      SELECT ID_ML_FEATURE_GENERATION FROM im.ML_FEATURE_GENERATION
      WHERE DATA_REFERENCIA = ? AND LANDMARK_WINDOW = ? AND SUMMARY_WINDOW = ?
    ", list(dataGeracao, as.integer(landmarkWindow), as.integer(summaryWindow)))
  )$ID_ML_FEATURE_GENERATION
  # Interrompe quando a geracao de features nao esta registrada
  if(length(idGeracao) == 0L){
    stop(glue::glue("Geracao de features nao registrada para {dataGeracao}"), call. = FALSE)
  }

  ## Conteudo da lineage
  # Documentos de auditoria dos CTAS, na ordem de execucao
  conteudoLineage <- paste0(
    '{"steps":[',
    paste(vapply(lineageSteps, as.character, character(1L)), collapse = ","),
    "]}"
  )
  # SQL de cada CTAS, na ordem de execucao, devolvido por DbCreateTableMemoryFromQuery()
  queryLineage <- paste(
    vapply(lineageSteps, \(etapa) attr(etapa, "lineage_query"), character(1L)),
    collapse = "\n\n"
  )
  # Contrato no formato do evento de execucao do OpenLineage
  contratoLineage <- jsonlite::toJSON(
    x = list(
      eventType = "COMPLETE",
      eventTime = stringi::stri_datetime_format(Sys.time(), "yyyy-MM-dd'T'HH:mm:ssxxx"),
      producer = "urn:predictive-factory:producer:r-predictive-factory",
      schemaURL = "https://openlineage.io/spec/2-0-2/OpenLineage.json#/$defs/RunEvent",
      job = list(namespace = "predictive_factory", name = tolower(lineageName)),
      outputs = list(list(namespace = "oracle", name = paste0(lineageName, "_", sufixoTabela))),
      facets = list(
        artifact_object = "GENERATE_FEATURE_LINEAGE",
        data_referencia = as.character(dataGeracao),
        landmark_window = as.integer(landmarkWindow),
        summary_window = as.integer(summaryWindow),
        step_count = length(lineageSteps)
      )
    ),
    auto_unbox = TRUE
  )

  ## Gravacao
  # Substitui o registro anterior da mesma lineage e geracao
  DBI::dbExecute(
    conn = DuckdbConnection(),
    statement = DuckdbBindParams("DELETE FROM im.ML_FEATURE_LINEAGE WHERE ID_ML_FEATURE_GENERATION = ? AND LINEAGE_NAME = ?", list(as.integer(idGeracao[1L]), lineageName))
  )
  # Grava a lineage com o conteudo das etapas
  DBI::dbExecute(
    conn = DuckdbConnection(),
    statement = DuckdbBindParams("
      INSERT INTO im.ML_FEATURE_LINEAGE
        (ID_ML_FEATURE_GENERATION, LINEAGE_NAME, DATA_REFERENCIA, LINEAGE_CONTRACT, LINEAGE_CONTENT,
         LINEAGE_QUERY)
      VALUES (?, ?, ?, ?, ?, ?)
    ", list(
      as.integer(idGeracao[1L]), lineageName, dataGeracao,
      blob::as_blob(list(charToRaw(enc2utf8(as.character(contratoLineage))))),
      blob::as_blob(list(charToRaw(enc2utf8(conteudoLineage)))),
      enc2utf8(queryLineage)
    ))
  )

  ## Retorno
  # Retorna o nome da lineage
  return(invisible(lineageName))
}
####
## Fim
#
