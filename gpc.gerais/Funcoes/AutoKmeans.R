#' k-means com automacao para definir numero de clusters
#'
#' @param dados 
#' @param minCluster 
#'
#' @return
#' @export
#'
#' @examples
AutoKmeans <- function(dados, qtdClusters = 7L, minCluster = 3L){
  
  # Se nao definiu a quantidade de clusters
  if(is.na(qtdClusters)){
    
    Msg(yellow("Inicio da geracao automatizada de clusters"))
    
    # Carrega pacote 
    p_load(NbClust)
    
    # Apura clusters
    resultados <- NbClust(
      data = dados |> 
        as.matrix(),
      distance = "euclidean",
      method = "kmeans",
      index = "dindex",
      min.nc = minCluster
    )
    
    # Quantidade de clusters
    qtdClusters <- resultados$All.index |> 
      sort() |> 
      rev() %>%
      .[1] |> 
      names() |> 
      as.integer()
    
    Msg(yellow("Final da geracao automatizada de clusters"))
  } 
  
  # Cria modelo k means
  modelo <- kmeans(
    x = dados |> 
      as.matrix(),
    centers = qtdClusters
  )
  
  # Retorno da funcao
  return(modelo$cluster)
}
####
## Fim
#
