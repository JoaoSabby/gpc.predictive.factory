#' Tratamento de NA
#'
#' @param vetor 
#'
#' @return
#' @export
#'
#' @examples
TratamentoNA <- function(vetor){
  
  # Busca tratamento
  conteudoSeNA <- attr(vetor, "TratamentoNA")
  
  # Se nao possui tratamento
  if(is.null(conteudoSeNA)){
    return(vetor)
  }
  
  # Se nao possui tratamento
  if(is.na(conteudoSeNA)){
    return(vetor)
  }
  
  # Forca para inteiro
  if(is.integer(vetor)){
    conteudoSeNA <- as.integer(conteudoSeNA)
  } else if(is.logical(vetor)){
    conteudoSeNA <- as.logical(conteudoSeNA)
  } else if(is.character(vetor)){
    conteudoSeNA <- as.character(conteudoSeNA)
  }
    
  # Aplica tratamento
  vetor <- coalesce(vetor, conteudoSeNA)
  
  # Retorno da funcao
  return(vetor)
}
####
## Fim
#