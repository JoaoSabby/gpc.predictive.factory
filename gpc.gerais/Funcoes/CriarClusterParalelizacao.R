#' Criar Cluster para paralelizacao
#'
#' @param maxCores 
#'
#' @return
#' @export
#'
#' @examples
CriarClusterParalelizacao <- function(maxCores = 4L){

  # Quantidade de cores
  cores <- max(min(maxCores, (parallel::detectCores() -1L)), 2L)
  
  # Retorno da funcao
  return(snow::makeCluster(cores))
}
####
## Fim
#