#' Intervalo de confianca inicial
#'
#' @param vetor 
#'
#' @return
#' @export
#'
#' @examples
IntervaloConfiancaInicial <- function(valores){
  
  # Intervalo de confianca inicial
  icInicial <- IntervaloConfianca(valores)["IC_Ini"] |> 
    as.double()
  
  # Retorno da funca
  return(icInicial)
}
####
## Fim
#
