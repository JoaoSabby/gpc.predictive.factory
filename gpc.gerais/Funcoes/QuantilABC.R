#' Define quantis ABC 
#'
#' @param valores 
#'
#' @return
#' @export
#'
#' @examples
QuantilABC <- function(valores, quantis = c(0.95, 0.75)){
  
  # Define quantis ABC 
  quantisABC <- case_when(
    (valores > quantile(valores, probs = quantis[1], na.rm = TRUE)) ~ "A",
    (valores > quantile(valores, probs = quantis[2], na.rm = TRUE)) ~ "B",
    TRUE                                                            ~ "C"
  )
  
  # Retorno da funcao
  return(quantisABC)
}
####
## Fim
#