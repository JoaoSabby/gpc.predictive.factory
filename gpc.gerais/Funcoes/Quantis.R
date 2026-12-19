#' Atribuicao de quantis
#'
#' @param valores 
#' @param qtdQuantis 
#'
#' @return
#' @export
#'
#' @examples
Quantis <- function(valores, qtdQuantis){
  
  # Busca a quantidade de quantis valida
  for(numQuantis in qtdQuantis){
    
    quantiles <- quantile(
      x = valores, 
      probs = (1L:numQuantis / numQuantis)
    )
    
    # Verifica se todos os quantis sao diferentes
    encontrouQtdQuantis <- numQuantis == (
      quantiles |> 
        round(
          digits = 0
        ) |> 
        n_distinct()
    )
    
    # Se finalizou busca
    if(encontrouQtdQuantis){
      break()
    }
  }
  
  # Se encontrou a quantidade de quantis
  if(encontrouQtdQuantis){
    # Quantidade de quantis encontrada
    qtdQuantis <- numQuantis
  } else {
    # Assume um quantil
    qtdQuantis <- 1L
  } 

  # Objeto para quantis  
  quantis <- double(
    length = length(valores)
  )
  
  # Nomes dos quantiles
  nomesQuantiles <- names(quantiles) |> 
    str_remove_all(
      pattern = "\\%"
    ) |> 
    as.double()
  
  # Atribui quantis
  for(quantil in 1:(length(quantiles))){
    quantis[(valores <= quantiles[quantil]) & (quantis == 0)] <- nomesQuantiles[quantil]
  }
  
  # Retorno da funcao
  return(quantis)
}
####
## Fim
#
