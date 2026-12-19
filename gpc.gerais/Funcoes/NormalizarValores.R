#' Reescalar valores 
#'
#' @param valores 
#'
#' @return
#' @export
#'
#' @examples
NormalizarValores <- function(valores, limiteInicial = 0, limiteFinal = 1){
  
  # Reescalar valores 
  valoresNormalizados <- ((limiteFinal - limiteInicial) / 
    (max(valores, na.rm = TRUE) - min(valores, na.rm = TRUE)) *
    (valores - max(valores, na.rm = TRUE))) + limiteFinal
  
  # Retorno da funcao
  return(valoresNormalizados) 
}
####
## Fim
#