#' Extrai especificidade matriz de confusao
#'
#' @param matrizConfusao 
#'
#' @return
#' @export
#'
#' @examples
MatrizConfusaoEspecificidade <- function(matrizConfusao){
  
  # Calcula acuracia
  especificidade <- matrizConfusao$byClass["Specificity"] |> 
    round(digits = 4L)
  
  # Retorno da funcao
  return(especificidade)
}
####
## Fim
#
