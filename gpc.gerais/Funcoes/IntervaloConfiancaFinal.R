#' Intervalo de confianca final
#'
#' @param vetor 
#'
#' @return
#' @export
#'
#' @examples
IntervaloConfiancaFinal <- function(valores){
  
  # Intervalo de confianca final
  icFinal <- IntervaloConfianca(valores)["IC_Fim"] |> 
    as.double()
  
  # Retorno da funcao
  return(icFinal)
}
####
## Fim
#
