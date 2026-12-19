#' Atribui tipo de sumarizacao padrao - Media
#'
#' @param vetor 
#'
#' @return
#' @export
#'
#' @examples
AtribuirSumarizacaoMedia <- function(vetor){
  
  #  Atribui tipo de sumarizacao padrao - Mediana
  attr(vetor, "Sumarizacao") <- "Media"
  
  # Retorno da funcao
  return(vetor)
}
####
## Fim
#