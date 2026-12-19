#' @title Preparar uma consulta DuckDB para coleta no R
#'
#' @usage
#' DuckdbCollect(query)
#'
#' @description
#' Ajusta a projeção de consultas provenientes da extensão oracle antes da coleta.
#' O chamador identifica a conexão DuckDB e executa a coleta do resultado.
#'
#' @details
#' O template duckdb_query_cast.sql recebe o SELECT como parâmetro vinculado.
#' A identificação da origem usa o tipo do catálogo no ATTACH ou a chamada direta
#' a oracle_query ou oracle_scan. Consultas locais, mistas, via oraduck ou com
#' referências de origem não resolvidas, inclusive CTEs sem qualificação, passam
#' sem ajuste. A inspeção usa os tipos da projeção final, inclusive para aliases.
#'
#' @section Conversões:
#' \itemize{
#'   \item Indicadores com prefixo literal IND_ e tipo DECIMAL(1,0) tornam-se
#'   lógicos. Zero equivale a FALSE, valores não zero a TRUE e NULL a NA.
#'   \item Para os demais DECIMAL(p,0), aplica-se INTEGER até nove dígitos e
#'   BIGINT de dez a dezoito. Para exatidão de 64 bits no R, configurar a conexão
#'   com \code{bigint = "integer64"}. Decimais fracionários mantêm o tipo.
#'   \item DATA_REFERENCIA do tipo TIMESTAMP sem fuso torna-se DATE. A conversão
#'   descarta a hora segundo a convenção do projeto para essa coluna.
#' }
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(DuckdbCollect, code = FALSE),
#'   "DuckdbCollect_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(DuckdbCollect, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "DuckdbCollect_dependencias")`
#'
#' @param query Consulta lazy do dbplyr; consultas de outras conexões são devolvidas
#'   sem alteração.
#'
#' @returns Consulta lazy com os mesmos nomes, ordem das colunas e agrupamento.
#'   Retorna o próprio objeto de entrada quando nenhum ajuste se aplica.
#'
#' @seealso \code{\link[dplyr]{collect}}, \code{\link[dbplyr]{sql_render}}.
#' @references
#' DuckDB. Describe. \url{https://duckdb.org/docs/2.0/guides/meta/describe}
#'
#' @examples
#' \dontrun{
#' # Db deve apontar para o catálogo Oracle anexado à conexão DuckDB.
#' consulta <- DuckdbCollect(Db("CLIENTE"))
#' dados <- collect(consulta)
#' }
#' @md
#' @importFrom DBI dbGetQuery
#' @importFrom dbplyr remote_con sql_render
#' @importFrom dplyr group_by groups sql tbl
#' @export
DuckdbCollect <- function(query){
  
  # Consultas de outras conexoes (ex.: Oracle via ROracle) seguem sem ajuste
  if(!"tbl_duckdb_connection" %in% class(query)){
    return(query)
  }
  
  # Guarda conexao
  queryConnect <- remote_con(query)
  
  # O template concentra as regras de conversao; a consulta entra em $1 como
  # texto vinculado
  castTemplate <- TemplateRender(
    fileTemplate = "duckdb_query_cast.sql",
    tagsTemplate = list(
      tag_reference_date = "DATA_REFERENCIA"
    )
  )
  
  # O DuckDB retorna o SELECT ajustado, ou NULL quando a coleta pode seguir sem ajuste
  adjustedSql <- dbGetQuery(
    conn = queryConnect, 
    statement = castTemplate, 
    params = list(as.character(sql_render(query)))
  )$query_sql
  
  # Sem ajuste aplicavel, a consulta original e devolvida
  if(is.na(adjustedSql)){
    return(query)
  }
  
  # Reaproveita as colunas conhecidas e mantem os grupos na coleta pelo dplyr
  newQuery <- tbl(queryConnect, sql(adjustedSql), vars = colnames(query)) |>
    group_by(!!!groups(query))
  
  # Retorna query ajustada
  return(newQuery)
}
####
## Fim
#
