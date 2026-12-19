#' Verifica se pode executar um processo
#'
#' @details
#' Avalia a existencia dos arquivos de controle para decidir se
#' a execucao pode iniciar
#'
#' @param runPath Caminho da pasta da execucao do modelo
#'
#' @return TRUE indica que nao ha processo em andamento ou ja concluido
ShouldRun <- function(runPath){
  
  # Atribui a logica de permissao ao objeto
  podeExecutar <- !(ExistsRunLock(runPath) || ExistsRunCompleted(runPath))

  # Retorna se pode executar
  return(podeExecutar)
}
####
## Fim
#