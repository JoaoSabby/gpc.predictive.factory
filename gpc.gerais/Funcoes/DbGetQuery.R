#' Conexao com uma tabela
#'
#' @param tabela Tabela do banco de dados
#'
#' @return
#' @export
#'
#' @examples
DbGetQuery <- function(query){
  
  # Realiza consulta 
  dados <- dbGetQuery(
    conn = ConexaoDB(),
    statement = query
  ) |>
    as_tibble()
  
  # Grava log
  if(parSys$DbLog) {
    Log("Query executada: ", query)
  }
  
  # Retorna conexao da tabela
  return(dados)
}
####
## Fim
#
