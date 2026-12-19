#' Calcula erro de previsao
#'
#' @param previsao 
#' @param gabarito 
#' @param medida 
#'
#' @return
#' @export
#'
#' @examples
CalcularErroForecast <- function(previsao, gabarito, metrica){
  
  # Calcula erro de previsao
  erro <- error(
    method = metrica,
    true = gabarito,
    forecast = previsao
  )  
  
  # Retorno da funcao
  return(erro)
}
####
## Fim
#