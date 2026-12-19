#' Gera o plano de execução real para avaliar um SQL
#'
#' @param query SQL que tera o custo computacional analisado 
#'
#' @returns
#' @export
#'
#' @examples
DbExplainPlanReal <- function(query){
  
  # Executa a query sem retornar as linhas
  query |> 
    collect(n = 0)
  
  # Busca o plano de execucao
  explainPlan <- dbGetQuery(
    conn = ConexaoDB(), 
    statement = "SELECT * FROM TABLE(DBMS_XPLAN.DISPLAY_CURSOR(NULL, NULL, 'ALLSTATS LAST'))"
  )
  
  # Retorno da funcao
  return(explainPlan) 
}
#### 
## Fim
#
