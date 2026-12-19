#' Extrai a matriz da matriz de markov
#'
#' @param matrizMarkov 
#'
#' @return
#' @export
#'
#' @examples
MarkovGetMatrix <- function(matrizMarkov){
 
  # Extrai a matriz da matriz de markov
  matriz <- matrizMarkov |> 
    attr("transitionMatrix") 
  
  # Retorno da funcao
  return(matriz) 
}
####
## Fim
#
