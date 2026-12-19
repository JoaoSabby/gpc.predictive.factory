#' Criar Grafico Cluster 2D
#'
#' @param cluster 
#' @param titulo 
#'
#' @return
#' @export
#'
#' @examples
CriarGraficoCluster2D <- function(cluster, titulo = "Análise de cluster k-medoids") {
  clusplot(
    x = cluster$Clusters$data,
    clus = cluster$Clusters$clustering,
    color = TRUE,
    shade = TRUE,
    labels = 4,
    lines = 0,
    main = titulo,
    col.p = cluster$Clusters$clustering,
    col.clus = cluster$Clusters$clustering
  )  
  
}
####
## Fim
#