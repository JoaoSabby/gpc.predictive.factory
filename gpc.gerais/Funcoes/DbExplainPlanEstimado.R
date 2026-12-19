#' Gera o plano de execução para avaliar um SQL
#'
#' @param query SQL que tera o custo computacional analisado 
#'
#' @returns
#' @export
#'
#' @examples
DbExplainPlanEstimado <- function(query){
 
  # Extrai o SQL
  sql <- query |> 
    show_query() |> 
    sql_render()
  
  # Gera o plano de execucao
  dbExecute(
    conn = ConexaoDB(), 
    statement = str_c("EXPLAIN PLAN FOR ", sql)
  )  
  
  # Busca o plano de execucao
  explainPlan <- dbGetQuery(
    conn = ConexaoDB(), 
    statement = "SELECT * FROM TABLE(DBMS_XPLAN.DISPLAY())"
  )
  
  # Retorno da funcao
  return(explainPlan) 
}
#### 
## Fim
#
