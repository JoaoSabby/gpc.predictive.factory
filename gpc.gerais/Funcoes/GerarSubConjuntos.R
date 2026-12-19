#' Gera todos os subconjutos, com excecao do subconjunto vazio
#'
#' @param conjuntoCompleto Vetor com todos os elementos
#'
#' @return
#' @export
#'
#' @examples
GerarSubConjuntos <- function(conjuntoCompleto){
  
  #### Valida parametros ####
  if(missing("conjuntoCompleto")){
    ErroParametroNaoInformado("conjuntoCompleto")
  }
  # Se possui mais de 4095 subconjuntos
  if(length(conjuntoCompleto) > 12){
    stop("Numero de elementos nao pode ser maior que 12, pois gera mais de 4096 subconjuntos!")
  }
  
  #### Processamento ####
  subConjuntos <- apply(
    X = expand.grid(
      rep(
        x = list(c(FALSE, TRUE)), 
        times = length(conjuntoCompleto)
      )
    ),
    MARGIN = 1L,
    FUN = function(subConjunto){
      return(conjuntoCompleto[subConjunto])
    }
    
  )
  
  # Elimina conjunto vazio
  subConjuntos[[1]] <- NULL
  
  # Retorno da funcao
  return(subConjuntos)
}
####
## Fim
#