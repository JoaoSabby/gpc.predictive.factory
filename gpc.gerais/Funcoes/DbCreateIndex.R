#' Cria indice em tabelas
#'
#' @param nomeTabela 
#'
#' @return
#' @export
#'
#' @examples
DbCreateIndex <- function(nomeTabela, camposIndice){
  
  
  Msg("Criando indice com os campos ", str_c(camposIndice, collapse = ", "), " na tabela ", nomeTabela)
  
  # Cria indice
  try(
    expr = db_create_index(
      con = ConexaoDB(),
      table = nomeTabela,
      columns = camposIndice,
      name = str_c(
        "INDEX_", nomeTabela
      ),
      unique = FALSE
    ),
    silent = TRUE
  )
  
  # Comita criacao da tabelas
  dbCommit(
    conn = ConexaoDB()
  )
  
  # Funcao sem retorno
  invisible()
}
####
## Fim
#