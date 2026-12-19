#' Gera estatisticas de uma tabela do banco de dados
#'
#' @param tableName 
#' @param columnsGroupBy 
#' @param summaryColumns 
#'
#' @returns
#' @export
#'
#' @examples
DbStatsTable <- function(
  tableName = character(1L),
  columnsGroupBy = character(1L),
  summaryColumns = character(1L)
){
  
  # Query 
  querySQL <- TemplateRender(
    fileTemplate = "analytics_DQ_TABLE_STATS.sql",
    tagsTemplate = list(
      table_name = tableName,
      columns_group_by = columnsGroupBy,
      summary_columns = summaryColumns
    ) |> 
      glue::glue_sql(templateContent, .con = ConexaoDB())  
  )
  
  # Descreve script em processamento
  scriptProcess <- crayon::green(crayon::bold("\nProcessando SQL analytics_DQ_TABLE_STATS.sql\n"))
  
  # Exibe query que sera processada
  cat(
    str_c(
      scriptProcess,
      crayon::silver(querySQL), 
      scriptProcess, 
      collapse = "\n"
    ),
    fill = TRUE, 
    sep = "\n"
  )  

  # Cria tabela e persiste os dados em memoria
  tryCatch(
    expr = dbExecute(
      conn = ConexaoDB(),
      statement = querySQL
    ), 
    error = function(e) {
      stop(glue::glue("ERRO FATAL ao processar o template analytics_DQ_TABLE_STATS.sql:\n {e$message}"))
    }
  )
  
  # Funcao sem retorno
  invisible()
}
####
## Fim
# 
