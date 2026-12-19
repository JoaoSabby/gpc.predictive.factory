#' Extrai sensibilidade matriz de confusao
#'
#' @param matrizConfusao 
#'
#' @return
#' @export
#'
#' @examples
MatrizConfusaoSensibilidade <- function(matrizConfusao){
  
  # Calcula acuracia
  sensibilidade <- matrizConfusao$byClass["Sensitivity"] |> 
    round(digits = 4L)
  
  # Retorno da funcao
  return(sensibilidade)
}
####
## Fim
#
