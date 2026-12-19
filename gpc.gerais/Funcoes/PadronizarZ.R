#' Padronizar em Z Score
#'
#' @param vetor 
#'
#' @return
#' @export
#'
#' @examples
PadronizarZ <- function(vetor){
  
  # Se nao for numerico
  if(!is.numeric(vetor)){
    # Retorno da funcao
    return(vetor)
  }
  
  # Padronizar em Z Score
  vetor <- ((vetor - mean(vetor, na.rm = TRUE)) / sd(vetor, na.rm = TRUE))
  
  # Retorno da funcao
  return(vetor)
}
####
## Fim
#