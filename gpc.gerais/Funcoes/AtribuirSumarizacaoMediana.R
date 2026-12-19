#' Atribui tipo de sumarizacao padrao - Mediana
#'
#' @param vetor 
#'
#' @return
#' @export
#'
#' @examples
AtribuirSumarizacaoMediana <- function(vetor){
  
  #  Atribui tipo de sumarizacao padrao - Mediana
  attr(vetor, "Sumarizacao") <- "Mediana"
  
  # Retorno da funcao
  return(vetor)
}
####
## Fim
#