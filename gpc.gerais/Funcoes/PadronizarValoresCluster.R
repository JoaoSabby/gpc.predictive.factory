#' Padroniza valores para utilizar cluster (k-medoids)
#'
#' @param valores
#'
#' @return
#' @export
#'
#' @examples
PadronizarValoresCluster <- function(valores){
  
  # Apura o deslocamento
  deslocamento <- min(valores)
  
  # Se for negativo
  if(deslocamento < 0){
    valores <- log(valores + 1 - deslocamento)
  } else {
    valores <- log(valores + 1)
  }
  
  # Padroniza valores
  valores <- as.double(scale(valores))
  
  # Retorno da funcao
  return(valores)
}
####
## Fim
#