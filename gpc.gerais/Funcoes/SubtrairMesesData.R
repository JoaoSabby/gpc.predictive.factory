#' Subtrair meses de uma data
#'
#' @param dataFinal 
#' @param qtdMesesSubtrair 
#' @param ultimoDia 
#'
#' @return
#' @export
#'
#' @examples
SubtrairMesesData <- function(dataFinal, qtdMesesSubtrair = 1L, ultimoDia = FALSE){
  
  # Data
  novaData <- ymd(dataFinal)
  
  # Ajusta para o dia 1
  day(novaData) <- 1L
  
  # Se deve colocar no ultimo dia do mes
  if(ultimoDia){
    # Subtrai meses e posiciona no ultimo dia do mes
    novaData <- (novaData - months(qtdMesesSubtrair - 1L) - days(1L))
  } else {
    # Subtrai meses e posiciona no primeiro dia do mes
    novaData <- (novaData - months(qtdMesesSubtrair))
  }
  
  # Retorno da funcao
  return(novaData)
}
####
## Fim
#