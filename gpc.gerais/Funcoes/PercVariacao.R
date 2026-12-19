#' Percentual de variacao
#'
#' @param vetor 
#'
#' @return
#' @export
#'
#' @examples
PercVariacao <- function(vetor){
  
  # Calcula percentual de variacao
  percVariacao <- sd(vetor) / mean(vetor) * 100L
  
  # Retorno da funcao
  return(percVariacao)
}
####
## Fim
#