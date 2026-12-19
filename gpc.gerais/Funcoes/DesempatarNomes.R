#' Desempata nomes duplicados
#'
#' @param nomes 
#'
#' @return
#' @export
#'
#' @examples
DesempatarNomes <- function(nomes){
  
  #### Valida parametros ####
  if(missing("nomes")){
    ErroParametroNaoInformado("nomes")
  }
  
  #### Processamento ####
  
  
  for(i in 1:length(nomes)){
    
    # Inicializa contator nomes duplicados
    cont <- 0L
    
    for(j in 1:length(nomes)){
      if(i == j){
        next()
      }
      
      if(nomes[i] == nomes[j]){
        cont <- cont + 1L
        nomes[j] <- str_c(nomes[j], "_", cont)
      }
    }
  }
  
  # Retorno da funcao
  return(nomes)
}
####
## Fim
#