#' Percentual coeficiente de variacao
#'
#' @param valores 
#'
#' @return
#' @export
#'
#' @examples
PercCoefVar <- function(valores){
  
  # Percentual coeficiente de variacao
  percCoefVar <- sd(valores, na.rm = TRUE) / mean(valores, na.rm = TRUE) * 100
  
  # Retorno da funcao
  return(percCoefVar) 
}
####
## Fim
#