#' Atribuir funcao de sumarizacao
#'
#' @param funcao 
#'
#' @return
#' @export
#'
#' @examples
AtribuirSumarizacao <- function(vetor, funcao){
  
  #  Atribuir funcao do tipo de sumarizacao
  attr(vetor, "Sumarizacao") <- funcao
  
  # Retorno da funcao
  return(vetor)
}
####
## Fim
#