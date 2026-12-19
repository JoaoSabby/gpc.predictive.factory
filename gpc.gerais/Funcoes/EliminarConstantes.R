#' Elimina colunas com conteudo constate
#'
#' @param vetor 
#'
#' @return
#' @export
#'
#' @examples
EliminarConstantes <- function(dados){
  
  # Elimina colunas com conteudo constante
  dados %<>% 
    mutate_all(
      function(coluna){
        
        # Omite NA
        vetor <- na.omit(coluna)
        
        # Se nao possui conteudo
        if(length(vetor) == 0){
          # Elimina variavel
          NULL
          # Se o conteudo for uma constante
        } else if(all(vetor[1] == vetor)){
          # Elimina variavel
          NULL
        } else {
          # Mantem variavel
          return(coluna)
        }
      }
    )
  
  # Retorno da funcao
  return(dados)
}
####
## Fim
#