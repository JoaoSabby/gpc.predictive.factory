#' Quantidade de cores 
#'
#' @param maxCores Quantidade maxima de cores
#'
#' @return
#' @export
#'
#' @examples
QtdCores <- function(maxCores = NA, qtdCores = NA){ 
  
  # Quantidade limite de cores
  limiteCores <- as.integer(parallel::detectCores() / 2L)
  
  if(is.na(maxCores)){
    return(limiteCores)
  }
  
  # Função incluida devida a quebra de scripts que definiam apenas maxCores e não qtdCores
  if(is.na(qtdCores)){
    qtdCores <- maxCores
  }
  
  # Se superou o limite de cores
  if(qtdCores > limiteCores){
    qtdCores <- limiteCores
  }
  
  # Retorno da funcao
  return(qtdCores)
}
####
## Fim
#