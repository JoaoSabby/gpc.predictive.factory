#' Quantil 25
#'
#' @param valores 
#'
#' @return
#' @export
#'
#' @examples
Quantil_25 <- function(valores){
  
  # Quantil 25
  resultado <- quantile(valores, probs = 0.25)
  
  # Retorno da funcao
  return(resultado)
}
####
## Fim
#