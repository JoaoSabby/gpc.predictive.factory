#' Espaco em disco utilizado pelo mysql
#'
#' @return
#' @export
#'
#' @examples
MySQL_EspacoDiscoUtilizado <- function(){
  
  # Busca o espaco em disco utilizado
  resultado <- dbGetQuery(
    conn = ConexaoDB(),
    statement = "SELECT table_schema 'Schema', sum(data_length + index_length) / 1024 / 1024 / 1024 'GB' FROM information_schema.TABLES GROUP BY table_schema;"
  ) |> 
    as_tibble()
  
  # Retorno da funcao
  return(resultado)
}
####
## Fim
#
