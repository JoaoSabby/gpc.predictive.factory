#' @title Consultar as Lineages de uma Geração pela Macro VW_ML_FEATURE_LINEAGE
#'
#' @usage
#' DbQuery_VW_ML_FEATURE_LINEAGE(dataReferencia, landmarkWindow, summaryWindow,
#'   lineageName = NULL)
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' Consulta no Oracle Database a macro de tabela `VW_ML_FEATURE_LINEAGE`, que abre em
#' colunas o contrato e a auditoria de cada etapa das lineages de uma geração, e devolve
#' o resultado em um tibble. Os filtros vão como bind variables.
#'
#' @details
#' Cada linha é uma etapa de uma lineage, repetida para cada item das listas da auditoria
#' (coluna `NODE_NAME`). As colunas estão descritas no template
#' `oracle_create_function_VW_ML_FEATURE_LINEAGE.sql.template`, criado por
#' `DeployOracle()`. Com `lineageName = NULL`, traz todas as lineages da geração. A data
#' vai como texto `AAAA-MM-DD` e é convertida no SQL por `TO_DATE`, ainda como bind
#' variable, para não depender do fuso da sessão do R e do Oracle.
#'
#' @section Funções Chamadas:
#' ```{mermaid}
#' flowchart LR
#'   DbQuery_VW_ML_FEATURE_LINEAGE --> ConexaoDB
#'   DbQuery_VW_ML_FEATURE_LINEAGE --> dbGetQuery
#' ```
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(DbQuery_VW_ML_FEATURE_LINEAGE, code = FALSE),
#'   "DbQuery_VW_ML_FEATURE_LINEAGE_fluxo")`
#'
#' @param dataReferencia `Date` de comprimento 1 com a data de referência da geração.
#' @param landmarkWindow Inteiro de comprimento 1 com a janela de histórico da geração.
#' @param summaryWindow Inteiro de comprimento 1 com a janela de agregação da geração.
#' @param lineageName Vetor de caracteres de comprimento 1 com o nome da lineage, ou
#'   `NULL` (padrão) para todas.
#'
#' @returns Tibble com uma linha por etapa e item de lista das lineages.
#'
#' @author
#' {{< include /docs/authors.qmd >}}
#'
#' @examples
#' \dontrun{
#' lineage <- DbQuery_VW_ML_FEATURE_LINEAGE(
#'   dataReferencia = as.Date("2026-08-01"),
#'   landmarkWindow = 12L,
#'   summaryWindow = 3L,
#'   lineageName = "IM_ML_CLIENTE"
#' )
#' }
#'
#' @seealso \code{\link{DbQuery_ML_FEATURE}}, \code{\link{DbQuery_ML_MODEL}}
#'
#' @references
#' Oracle. Database PL/SQL Language Reference 19c: SQL_MACRO Clause.
#' \url{https://docs.oracle.com/en/database/oracle/oracle-database/19/lnpls/SQL_MACRO-clause.html}
#'
#' @importFrom DBI dbGetQuery
#'
#' @export
DbQuery_VW_ML_FEATURE_LINEAGE <- function(dataReferencia, landmarkWindow, summaryWindow,
  lineageName = NULL){

  ## Validacao
  # Cada filtro deve ter um unico valor
  filtros <- list(dataReferencia, landmarkWindow, summaryWindow)
  isFiltroUnico <- all(lengths(filtros) == 1L) && !anyNA(unlist(filtros))

  # A lineage e nula ou um unico texto
  isLineageValida <- is.null(lineageName) || rlang::is_string(lineageName)

  # Interrompe quando algum filtro nao tem valor unico
  if(!isFiltroUnico || !isLineageValida){
    cli::cli_abort("Os filtros da VW_ML_FEATURE_LINEAGE devem ter um único valor, sem NA.")
  }

  # Lineage nula vai como NULL para a macro trazer todas
  if(is.null(lineageName)){
    lineageName <- NA_character_
  }

  ## Consulta
  # Consulta a macro com os filtros como bind variables posicionais
  lineage <- DBI::dbGetQuery(
    conn = ConexaoDB(),
    statement = "SELECT * FROM VW_ML_FEATURE_LINEAGE(TO_DATE(:1, 'YYYY-MM-DD'), :2, :3, :4)",
    data = tibble::tibble(
      dataReferencia = as.character(as.Date(dataReferencia)),
      landmarkWindow = as.integer(landmarkWindow),
      summaryWindow = as.integer(summaryWindow),
      lineageName = lineageName
    )
  ) |>
    tibble::as_tibble()

  ## Retorno
  # Etapas das lineages da geracao
  return(lineage)
}
####
## Fim
#
