#' Deleta fisicamente o arquivo RUNNING.lock do diretorio informado
#'
#' @param runPath Caminho da pasta da execucao do modelo
#'
#' @return Invisivel. Remove o arquivo se ele existir
DeleteRunLock <- function(runPath){
  
  # Caminho do arquivo
  lockPath <- file.path(runPath, "RUNNING.lock")
  
  # Remove o arquivo apenas se ele for encontrado
  if (file.exists(lockPath)) {
    file.remove(lockPath)
  }
  
  # Funcao sem retorno visivel
  invisible()
}
####
## Fim
#