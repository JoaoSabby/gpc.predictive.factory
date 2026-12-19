#' Sumarizacao por tipo
#'
#' @param vetor 
#'
#' @return
#' @export
#'
#' @examples
Sumarizacao <- function(vetor){
  
  # Busca tipo de sumarizacao
  tipoSumarizacao <- attr(vetor, "Sumarizacao")
  
  # Se nao foi definida
  if(is.null(tipoSumarizacao)){
    if(is.numeric(tipoSumarizacao)){
      resultado <- median(vetor, na.rm = TRUE)
    } else {
      resultado <- vetor[1]
    }
    # Se for por funcao
  } else if(is.function(tipoSumarizacao)){
    resultado <- tipoSumarizacao(vetor)
    # Se for mediana
  } else if(tipoSumarizacao == "Mediana"){
    resultado <- median(vetor, na.rm = TRUE)
    # Se for media
  } else if(tipoSumarizacao == "Media"){
    resultado <- mean(vetor, na.rm = TRUE)
    # Se for primeiro
  } else if(tipoSumarizacao == "First"){
    resultado <- vetor[1]
    # Se for ultimo
  } else if(tipoSumarizacao == "Last"){
    resultado <- vetor[length(vetor)]
  } else {
    resultado <- NA
  }
  
  # Retorno da funcao
  return(resultado)
}
####
## Fim
##