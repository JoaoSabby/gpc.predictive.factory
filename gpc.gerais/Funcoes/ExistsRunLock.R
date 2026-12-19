#' Verifica se existe arquivo de lock de execucao
#'
#' @details
#' Indica se ha uma execucao em andamento para o modelo
#'
#' @param runPath Caminho da pasta da execucao do modelo
#'
#' @return TRUE se RUNNING.lock existir. FALSE caso contrario
ExistsRunLock <- function(runPath){
  
  # Define o caminho do arquivo de lock
  lockPath <- file.path(runPath, "RUNNING.lock")
  
  # Retorna TRUE ou FALSE conforme existencia do arquivo
  file.exists(lockPath)
}
####
## Fim
#