#' Verifica se a execucao do modelo foi concluida
#'
#' @details
#' Indica se o pipeline ja foi executado ate o fim com sucesso
#'
#' @param runPath Caminho da pasta da execucao do modelo
#'
#' @return TRUE se RUN_COMPLETED existir. FALSE caso contrario
ExistsRunCompleted <- function(runPath){
  
  # Define o caminho do arquivo de conclusao
  completedPath <- file.path(runPath, "RUN_COMPLETED")
  
  # Retorna TRUE ou FALSE conforme existencia do arquivo
  file.exists(completedPath)
}
####
## Fim
#