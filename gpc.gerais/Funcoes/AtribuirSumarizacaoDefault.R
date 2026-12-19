#' Atribui tipo de sumarizacao padrao
#'
#' @param vetor 
#'
#' @return
#' @export
#'
#' @examples
AtribuirSumarizacaoDefault <- function(vetor){
  
  # Se ja possui sumarizacao
  if(!is.null(attr(vetor, "Sumarizacao"))){
    # Retorno da funcao
    return(vetor)
  }
  
  # Se for inteiro
  if(is.integer(vetor)){
    vetor <- AtribuirSumarizacaoFirst(vetor)
  # Se for numerico
  } else if(is.numeric(vetor)){
    vetor <- AtribuirSumarizacaoMediana(vetor)
    # Se for logico
  } else if(is.logical(vetor)){
    vetor <- AtribuirSumarizacaoFirst(vetor)
    # Se fator
  } else if(is.factor(vetor)){
    vetor <- AtribuirSumarizacaoFirst(vetor)
    # Se character
  } else if(is.character(vetor)){
    vetor <- AtribuirSumarizacaoFirst(vetor)
    # Outros
  } else {
    vetor <- AtribuirSumarizacaoNao(vetor)
  }
  
  # Retorno da funcao
  return(vetor)
}
####
## Fim
#