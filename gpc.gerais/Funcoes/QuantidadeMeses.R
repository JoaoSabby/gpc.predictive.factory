#' Calcula a quantidade de meses
#'
#' @param dataInicial 
#' @param dataFinal 
#'
#' @return
#' @export
#'
#' @examples
QuantidadeMeses <- function(dataInicial, dataFinal){
 
  # Calcula quantidade de meses
  qtdMeses <- seq.Date(
    from = ymd(dataInicial),
    to = ymd(dataFinal),
    by = "month"
  ) |> 
    length()
  
  # Retorno da funcao
  return(qtdMeses) 
}
####
##
#
