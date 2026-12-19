#' Cores de cada segmento
#'
#' @param qtdCores Quantidade de cores a serem utilizados na paralelizacao
#'
#' @return Paleta de cores de cada segmento
#' @export
#'
#' @examples
CoresSegmentos <- function(qtdCores = 16L){
  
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
    "#8B4500", # AFI Tomador Superior
    "#CD6600", # AFI Tomador
    "#EE9A00", # AFI Ambos
    "#FFA500", # AFI Investidor
    "#FFC125", # AFI Neutro
    
    "#006400", # PER Tomador Superior
    "#458B00", # PER Tomador
    "#00CD00", # PER Ambos
    "#00FF00", # PER Investidor
    "#90EE90", # PER Neutro
    
    "#00008B", # VAR Tomador Superior
    "#0000CD", # VAR Tomador
    "#1874CD", # VAR Ambos
    "#4F94CD", # VAR Investidor
    "#87CEFA", # VAR Neutro
    
    "#BEBEBE"  # Inativo
  )[1L:qtdCores]

  # Retorno da funcao
  return(coresSegmentos)
}
####
## Fim
#