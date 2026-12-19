#' Cores de cada segmento - 2 opcao
#'
#' @param qtdCores Quantidade de cores a serem utilizados na paralelizacao
#'
#' @return Paleta de cores de cada segmento
#' @export
#'
#' @examples
CoresSegmentos2 <- function(qtdCores = 16L){
  
  # # Cores por segmentos
  # coresSegmentos <- c(
  #   "darkorange4", "darkorange3", "orange2",
  #   "orange", "goldenrod1", "darkgreen",
  #   "chartreuse4", "green3", "green",
  #   "lightgreen", "darkblue", "blue3",
  #   "dodgerblue3", "steelblue3", "lightskyblue",
  #   "grey" 
  # )[1:qtdCores]
  
  # Cores por segmentos
  coresSegmentos <- c(
    "#FFC125", # AFI Neutro
    "#FFA500", # AFI Investidor
    "#EE9A00", # AFI Ambos
    "#CD6600", # AFI Tomador
    "#8B4500", # AFI Tomador Superior
    
    "#90EE90", # PER Neutro
    "#00FF00", # PER Investidor
    "#00CD00", # PER Ambos
    "#458B00", # PER Tomador
    "#006400", # PER Tomador Superior
    
    "#87CEFA", # VAR Neutro
    "#4F94CD", # VAR Investidor
    "#1874CD", # VAR Ambos
    "#0000CD", # VAR Tomador
    "#00008B", # VAR Tomador Superior
    
    "#BEBEBE"  # Inativo
  )[1L:qtdCores]
  
  # Retorno da funcao
  return(coresSegmentos)
}
####
## Fim
#