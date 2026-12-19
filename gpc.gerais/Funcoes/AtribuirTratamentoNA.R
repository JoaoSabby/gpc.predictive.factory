#' Atribui tratamento de missing values NA
#'
#' @param vetor 
#'
#' @return
#' @export
#'
#' @examples
AtribuirTratamentoNA <- function(vetor, conteudoSeNA){
  
  # Se for factor
  if(is.factor(vetor)){
    
    # Adiciona level
    vetor <- fct_expand(
      f = vetor,
      conteudoSeNA
    )
    
    # Conteudo se missing values
    attr(vetor, "TratamentoNA") <- conteudoSeNA |> 
      factor(
        levels = levels(vetor),
        ordered = is.ordered(vetor)
      )
  } else {
    # Conteudo se missing values
    attr(vetor, "TratamentoNA") <- conteudoSeNA
  }
  
  # Retorno da funcao
  return(vetor)
}
####
## Fim
#
