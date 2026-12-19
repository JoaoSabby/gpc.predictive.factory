#' Media movel 
#'
#' @param valores Vetor com valores
#' @param janela Janela para media movel
#'
#' @return
#' @export
#'
#' @examples
MediaMovel <- function(valores, janela){
  
  # Ajusta janela
  janela <- janela[1] |> 
    as.integer()
  
  # Se possui somente um elemento
  if((length(valores) <= janela) | (janela < 2)){
    # Assume o proprio valor
    return(valores)
  }
  
  # Calcula media movel
  mediaMovel <- movavg(
    x = valores, 
    n = janela,
    type = "s"
  )
  
  # Retorno da funcao
  return(mediaMovel) 
}
####
## Fim
#
