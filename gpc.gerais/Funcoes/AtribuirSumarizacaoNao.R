#' Atribui tipo de sumarizacao padrao - Nenhum
#'
#' @param vetor 
#'
#' @return
#' @export
#'
#' @examples
AtribuirSumarizacaoNao <- function(vetor){
  
  #  Atribui tipo de sumarizacao padrao - Nenhum
  attr(vetor, "Sumarizacao") <- "Nao"
  
  # Retorno da funcao
  return(vetor)
}
####
## Fim
#