#' Padroniza e converte character para Numeric
#'
#' @param vetor
#'
#' @return
#' @export
#'
#' @examples
PadronizarNumeric <- function(vetor){
  
  # Se ja for numerico
  if(is.numeric(vetor)){
    return(vetor)
  }
  
  # Retorno da funcao
  return(
    # Converte para numeric
    as.numeric(
      # Substitui decimal "," por "."
      sub(
        pattern = ",",
        replacement = ".",
        x = vetor
      )
    )
  )
}
####
## Fim
#