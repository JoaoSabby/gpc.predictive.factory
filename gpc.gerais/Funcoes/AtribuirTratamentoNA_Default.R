#' Atribui tratamento de missing values padrao 
#'
#' @param vetor 
#'
#' @return
#' @export
#'
#' @examples
AtribuirTratamentoNA_Default <- function(vetor){
  
  # Se ja esta definido o atributo para preencher NA
  if(!is.null(attr(vetor, "ConteudoSeNA"))){
    # Retorno da funcao
    return(vetor)
  }
  
  # Se for data
  if(class(vetor)[1] == class(as.Date(NA))){
    vetor <- AtribuirTratamentoNA(
      vetor = vetor,
      conteudoSeNA = NA
    )
    # Se for numerico inteiro
  } else if(is.integer(vetor)){
    vetor <- AtribuirTratamentoNA(
      vetor = vetor,
      conteudoSeNA = 0L
    )
    # Se for double
  } else if(is.double(vetor)){
    vetor <- AtribuirTratamentoNA(
      vetor = vetor,
      conteudoSeNA = 0
    )
    # Se for logico
  } else if(is.logical(vetor)){
    vetor <- AtribuirTratamentoNA(
      vetor = vetor,
      conteudoSeNA = FALSE
    )
    # Se for campo categorico ou ordinal (factor)
  } else if(is.factor(vetor)){
    vetor <- AtribuirTratamentoNA(
      vetor = vetor,
      conteudoSeNA = "Missing"
    )
    # Excecao
  } else {
    vetor <- AtribuirTratamentoNA(
      vetor = vetor,
      conteudoSeNA = as.character(NA)
    )
  }
  
  # Retorno da funcao
  return(vetor)
}
####
## Fim
#