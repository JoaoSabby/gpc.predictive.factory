#' Verifica se a tabela e longitudinal
#'
#' @param tabela 
#'
#' @return
#' @export
#'
#' @examples
Longitudinal <- function(tabela){
  
  # Indica se e longitudinal
  longitudinal <- Tabela(tabela)$Tabela$Longitudinal
  
  # Retorno da funcao
  return(longitudinal)
}
####
## Fim
#