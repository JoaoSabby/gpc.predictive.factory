#' Atribui tipo de sumarizacao padrao - First
#'
#' @param vetor 
#'
#' @return
#' @export
#'
#' @examples
AtribuirSumarizacaoFirst <- function(vetor){
  
  #  Atribui tipo de sumarizacao padrao - First
  attr(vetor, "Sumarizacao") <- "First"
  
  # Retorno da funcao
  return(vetor)
}
####
## Fim
#