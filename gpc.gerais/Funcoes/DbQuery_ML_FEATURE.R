#' @title Consultar as Features de um Cliente com a Geração e a Lineage
#'
#' @usage
#' DbQuery_ML_FEATURE(dataReferencia, landmarkWindow, summaryWindow,
#'   sequenciaCliente, featureStore = FALSE, featureLineage = FALSE)
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' Consulta no Oracle Database as features de um cliente em uma geração, uma linha por
#' feature, juntando `ML_FEATURE_GENERATION`, `ML_FEATURE_STORE` e `ML_FEATURE_LINEAGE`
#' pelo template `oracle_select_ML_FEATURE.sql.template`, e devolve um tibble. Os filtros
#' vão como bind variables, então consultas de clientes ou gerações diferentes reusam o
#' mesmo cursor.
#'
#' @details
#' A geração (`ID_ML_FEATURE_GENERATION`, `DATA_REFERENCIA`, `LANDMARK_WINDOW`,
#' `SUMMARY_WINDOW`), o cliente (`SEQUENCIA_CLIENTE`) e o nome da feature
#' (`FEATURE_NAME`) vêm sempre. Os blocos de informação, desligados por padrão,
#' acrescentam colunas:
#'
#' | Bloco | Colunas |
#' |---|---|
#' | `featureStore` | `FEATURE_VALUE`, valor da feature na `ML_FEATURE_STORE`, em texto |
#' | `featureLineage` | `LINEAGE_NAME`, `STEP_NUMBER`, `TAG_ID`, `TABLE_NAME`, `DATA_TYPE`, `SQL_ID`, `BIND_VARIABLES`, `QUERY_SHA256` e `QUERY_TEXT` da última etapa da lineage que gerou a feature |
#'
#' Sem o bloco `featureLineage`, o `QUERY_TEXT` (`CLOB`) não é lido e as linhas repetidas
#' (feature presente em mais de uma lineage) são removidas com `DISTINCT`. As colunas de
#' feature são lidas de `USER_TAB_COLUMNS` a cada chamada, então uma feature nova entra
#' sem manutenção; os números saem com ponto decimal e zero à esquerda (`0.5`).
#' A data vai como texto `AAAA-MM-DD` e é convertida no SQL por `TO_DATE`, ainda como
#' bind variable, para não depender do fuso da sessão do R e do Oracle.
#'
#' @section Funções Chamadas:
#' ```{mermaid}
#' flowchart LR
#'   DbQuery_ML_FEATURE --> TemplateRender
#'   DbQuery_ML_FEATURE --> ConexaoDB
#'   DbQuery_ML_FEATURE --> dbGetQuery
#' ```
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(DbQuery_ML_FEATURE, code = FALSE),
#'   "DbQuery_VW_ML_FEATURE_fluxo")`
#'
#' @param dataReferencia `Date` de comprimento 1 com a data de referência da geração.
#' @param landmarkWindow Inteiro de comprimento 1 com a janela de histórico da geração.
#' @param summaryWindow Inteiro de comprimento 1 com a janela de agregação da geração.
#' @param sequenciaCliente Inteiro de comprimento 1 com o cliente.
#' @param featureStore Lógico: traz o valor da feature (padrão: `FALSE`).
#' @param featureLineage Lógico: traz a lineage e o SQL que geraram a feature (padrão:
#'   `FALSE`).
#'
#' @returns Tibble com uma linha por feature (e lineage, quando a feature aparece em
#'   mais de uma), ordenado pelo nome da feature.
#'
#' @author
#' {{< include /docs/authors.qmd >}}
#'
#' @examples
#' \dontrun{
#' features <- DbQuery_ML_FEATURE(
#'   dataReferencia = as.Date("2026-08-01"),
#'   landmarkWindow = 12L,
#'   summaryWindow = 3L,
#'   sequenciaCliente = 12345L,
#'   featureStore = TRUE
#' )
#' }
#'
#' @seealso \code{\link{DbQuery_VW_ML_FEATURE_LINEAGE}}, \code{\link{DbQuery_ML_MODEL}}
#'
#' @references
#' Oracle. Database SQL Language Reference 19c: UNPIVOT e JSON_TABLE.
#' \url{https://docs.oracle.com/en/database/oracle/oracle-database/19/sqlrf/SELECT.html}
#'
#' @importFrom DBI dbGetQuery
#'
#' @export
DbQuery_ML_FEATURE <- function(dataReferencia, landmarkWindow, summaryWindow,
  sequenciaCliente, featureStore = FALSE, featureLineage = FALSE){

  ## Validacao
  # Cada filtro deve ter um unico valor
  filtros <- list(dataReferencia, landmarkWindow, summaryWindow, sequenciaCliente)
  isFiltroUnico <- all(lengths(filtros) == 1L) && !anyNA(unlist(filtros))

  # Cada bloco deve ser um logico TRUE ou FALSE
  isBlocoLogico <- rlang::is_bool(featureStore) && rlang::is_bool(featureLineage)

  # Interrompe quando algum filtro nao tem valor unico
  if(!isFiltroUnico){
    cli::cli_abort("Os filtros da DbQuery_ML_FEATURE devem ter um único valor, sem NA.")
  }

  # Interrompe quando algum bloco nao e TRUE ou FALSE
  if(!isBlocoLogico){
    cli::cli_abort("featureStore e featureLineage devem ser TRUE ou FALSE.")
  }

  # Blocos de informacao ligados
  blocos <- c("featureStore", "featureLineage")[c(featureStore, featureLineage)]

  ## Colunas
  # Colunas de cada bloco de informacao
  colunasBlocos <- list(
    featureStore = "FEATURE_VALUE",
    featureLineage = c(
      "LINEAGE_NAME", "STEP_NUMBER", "TAG_ID", "TABLE_NAME", "DATA_TYPE", "SQL_ID",
      "BIND_VARIABLES", "QUERY_SHA256", "QUERY_TEXT"
    )
  )

  # Colunas da geracao, do cliente e da feature, seguidas das dos blocos pedidos
  colunas <- c(
    "ID_ML_FEATURE_GENERATION", "DATA_REFERENCIA", "LANDMARK_WINDOW", "SUMMARY_WINDOW",
    "SEQUENCIA_CLIENTE", "FEATURE_NAME",
    unlist(colunasBlocos[blocos], use.names = FALSE)
  )
  listaColunas <- paste(colunas, collapse = ", ")

  # Sem a lineage, a feature presente em mais de uma lineage sairia repetida
  distinto <- ""
  if(!featureLineage){
    distinto <- "DISTINCT "
  }

  ## Features da store
  # Colunas de feature da store, na ordem da tabela
  colunasStore <- DBI::dbGetQuery(
    conn = ConexaoDB(),
    statement = paste(
      "SELECT COLUMN_NAME, DATA_TYPE FROM USER_TAB_COLUMNS",
      "WHERE TABLE_NAME = 'ML_FEATURE_STORE'",
      "AND COLUMN_NAME NOT IN ('ID_ML_FEATURE_GENERATION', 'DATA_REFERENCIA',",
      "'SEQUENCIA_CLIENTE') ORDER BY COLUMN_ID"
    )
  )
  nomesFeatures <- colunasStore$COLUMN_NAME

  # Valor em texto: numero com ponto decimal e zero a esquerda, demais pelo TO_CHAR
  colunasTexto <- data.table::fifelse(
    test = colunasStore$DATA_TYPE == "NUMBER",
    yes = glue::glue(
      "RTRIM(TO_CHAR(s.\"{nomesFeatures}\", 'FM99999999999999999990D99999999', ",
      "'NLS_NUMERIC_CHARACTERS=''.,'''), '.')"
    ),
    no = glue::glue("TO_CHAR(s.\"{nomesFeatures}\")")
  )
  colunasTexto <- glue::glue(", {colunasTexto} AS \"{nomesFeatures}\"")

  # Lista do UNPIVOT, com o nome da coluna como nome da feature
  colunasUnpivot <- glue::glue("\"{nomesFeatures}\" AS '{nomesFeatures}'")

  ## Consulta
  # Monta a consulta pelo template, com os filtros como bind variables posicionais
  consulta <- TemplateRender(
    fileTemplate = "oracle_select_ML_FEATURE.sql",
    tagsTemplate = list(
      tag_distinct = distinto,
      tag_columns = listaColunas,
      tag_feature_text_columns = paste(colunasTexto, collapse = ""),
      tag_feature_unpivot_columns = paste(colunasUnpivot, collapse = ", ")
    )
  )

  # Executa a consulta
  features <- DBI::dbGetQuery(
    conn = ConexaoDB(),
    statement = consulta,
    data = tibble::tibble(
      dataReferencia = as.character(as.Date(dataReferencia)),
      landmarkWindow = as.integer(landmarkWindow),
      summaryWindow = as.integer(summaryWindow),
      sequenciaCliente = as.integer(sequenciaCliente)
    )
  ) |>
    tibble::as_tibble()

  ## Retorno
  # Features do cliente
  return(features)
}
####
## Fim
#
