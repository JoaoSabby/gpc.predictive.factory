#' Padronizar character-factor
#'
#' @param vetorCharacter 
#'
#' @return
#' @export
#'
#' @examples
PadronizarFactor <- function(vetorCharacter){
  
  # Quantidade de conteudos unicos
  qtdUnicos <- length(unique(vetorCharacter))
  
  # Se for um vetorCharacter enumerado
  if((qtdUnicos < 256) & (qtdUnicos < length(vetorCharacter))){
    
    # Converter para factor
    vetorCharacter <- factor(vetorCharacter, ordered = TRUE)
  }
  
  # Retorno da funcao
  return(vetorCharacter)
}
####
## Fim
#