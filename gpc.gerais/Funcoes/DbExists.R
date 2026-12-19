#' @title Verificar se uma Consulta Retorna Registros
#'
#' @usage
#' DbExists(query_sql)
#'
#' @description
#' Verifica no Oracle se a consulta retorna ao menos um registro, sem transferir as
#' linhas para o R.
#'
#' @details
#' O SQL da consulta (\code{\link[dbplyr]{sql_render}}) é encapsulado pelo template
#' `query_exists_record.sql`, executado por \code{\link{DbExecuteTemplate}}, que
#' retorna a coluna `EXISTS_RECORD`.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(DbExists, code = FALSE),
#'   "DbExists_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(DbExists, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "DbExists_dependencias")`
#'
#' @param query_sql Consulta \pkg{dbplyr} (`tbl_lazy`) no Oracle.
#'
#' @returns Lógico de comprimento 1: `TRUE` quando há ao menos um registro.
#'
#' @seealso \code{\link{DbExecuteTemplate}}
#'
#' @references
#' Oracle Database SQL Language Reference 19c: EXISTS Condition.
#' \url{https://docs.oracle.com/en/database/oracle/oracle-database/19/sqlrf/EXISTS-Condition.html}
#'
#' @examples
#' \dontrun{
#' DbExists(Db("CLIENTE") |> dplyr::filter(SEQUENCIA_CLIENTE == 1L))
#' }
#'
#' @importFrom dbplyr sql_render
#' @export
DbExists <- function(query_sql){
  
  # Encapsula o SQL da consulta no template de verificacao de existencia
  existsRecord <- DbExecuteTemplate(
    fileTemplate = "query_exists_record.sql",
    tagsTemplate = list(
      tag_query_sql = sql_render(query_sql)
    )
  )
  
  # Converte para booleano
  existsRecord <- as.logical(existsRecord$EXISTS_RECORD[1])

  # Retorna se existe registro ou nao para query
  return(existsRecord)
}
####
## Fim
#
