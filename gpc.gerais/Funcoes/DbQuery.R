#' Executa uma query e retorna uma tabela
#'
#' @param queryText escalar character com a query
#'
#' @returns tabela resultado da query
#' @export
#'
#' @examples
DbQuery <- function(queryText){
  
  tryCatch(
    expr = DBI::dbGetQuery(
      conn = ConexaoDB(),
      statement = queryText
    ) |> 
      as_tibble(),
    error = function(erro) {
      stop(glue::glue("
        ERRO FATAL ao executar a query 
        ---------------
        {erro$message}"
      ), call. = TRUE)
    }
  )
}
####
## Fim
# 
