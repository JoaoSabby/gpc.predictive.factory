#' Extrai acuracia matriz de confusao
#'
#' @param matrizConfusao 
#'
#' @return
#' @export
#'
#' @examples
MatrizConfusaoAcuracia <- function(matrizConfusao){
  
  # Calcula acuracia
  acuracia <- ((matrizConfusao$table[1,1] + matrizConfusao$table[2,2]) / sum(matrizConfusao$table) * 100L) |> 
    round(digits = 2L)
  
  # Retorno da funcao
  return(acuracia)
}
####
## Fim
#
