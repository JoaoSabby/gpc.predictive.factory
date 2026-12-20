#' Grava tabela no banco de dados
#'
#' @param dados 
#' @param nomeTabela 
#' @param overwrite 
#' @param append 
#' @param camposIndice 
#'
#' @return
#' @export
#'
#' @examples
DbWriteTable <- function(dados, nomeTabela, overwrite = FALSE, append = FALSE, camposIndice){
  
  # # Se deve recriar a tabela
  # if(overwrite){
  #   # Remove a tabela
  #   DbDropTable(
  #     nomeTabela = nomeTabela
  #   )
  # }
  
  # Grava tabela no oracle 
  resultado <- try(
    expr = dbWriteTable(
      conn = ConexaoDB(),
      name = nomeTabela,
      value = dados,
      append = append,
      overwrite = overwrite,
      date = TRUE
    )
  )
  
  # Se nao houve erro na gravacao
  if(!Erro(resultado)){
    # Se teve sucesso
    if(resultado){
      cli_alert_success("Tabela {nomeTabela} gravada com sucesso!")
    }
  }
  
  # Se possui indices
  if(!missing(camposIndice)){
    
    # Se possui indices
    if(length(camposIndice) > 0){
      # Cria indices
      DbCreateIndex(
        nomeTabela = nomeTabela, 
        camposIndice = camposIndice
      )
    }
  }
  
  # Funcao sem retorno
  invisible()
}
####
## Fim
#