#' Deleta tabela no banco de dados
#'
#' @param nomeTabela Nome da tabela no banco de dados Oracle
#'
#' @return
#' @export
#'
#' @examples
DbDropTable <- function(nomeTabela){
  
  # Padroniza nome
  nomeTabela <- str_to_upper(nomeTabela)
  
  # Remove a tabela se ela já existir
  try(
    expr = dbRemoveTable(
      conn = ConexaoDB(), 
      name = nomeTabela
    ), 
    silent = TRUE
  )
  
  # Verifica se a tabela existe
  tabelaNaoRemovida <- dbExistsTable(
    conn = ConexaoDB(),
    name = nomeTabela
  )
  
  # Se a tabela ainda existe
  if(tabelaNaoRemovida){
    Msg(silver(glue("Tabela {nomeTabela} nao foi removida!")))
  } else {
    Msg(silver(glue("Tabela {nomeTabela} foi removida com sucesso!")))
  }
  
  # Funcao sem retorno
  return(invisible(TRUE))
}
####
## Fim
#
