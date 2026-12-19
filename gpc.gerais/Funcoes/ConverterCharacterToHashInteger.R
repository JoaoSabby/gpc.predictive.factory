#' Converte character para hash code inteiro
#'
#' @return
#' @export
#'
#' @examples
ConverterCharacterToHashInteger <- function(textos){
  
  # Converte character para hash code inteiro
  resultado <- sapply(
    X = textos,
    FUN = function(texto){
      texto |> 
        rlang::hash() |> 
        digest::digest2int()
      
    }
  )
  
  # Retorno da funcao
  return(resultado) 
}
####
## Fim
#
