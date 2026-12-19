#' Desconecta a conexao entre o R e o Oracle
#'
#' @examples
DbDisconnect <- function(){
  
  # Se existe conexao aberta
  if(!exists("conexaoDB")){
    # Retorna sucesso invisivel
    return(invisible(TRUE))
  }  
  
  # Limpa resultados
  try(lapply(DBI::dbListResults(conexaoDB), DBI::dbClearResult), silent = TRUE)
  
  # Desconecta
  try(DBI::dbDisconnect(conexaoDB), silent = TRUE)
  
  # Limpa endereco de conexao
  suppressWarnings(rm(conexaoDB, envir = .GlobalEnv))
  
  # Retorna sucesso invisivel
  return(invisible(TRUE))
}
####
## Fim
#