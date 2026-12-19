#' Cria grafico 3d de um cluster
#'
#' @param cluster 
#' @param sampleSize 
#'
#' @return
#' @export
#'
#' @examples
CriarGrafico3DCluster <- function(cluster, sampleSize = 0.001, tabelaLegenda = NULL){
  
  # Pacote grafico 3D
  library(plotly)
  
  # Gerar pca dos dados
  pca <- princomp(
    x = cluster$data,
    scores = TRUE,
    cor = TRUE
  )
  
  # Organiza dados
  if(is.null(tabelaLegenda)){
    dados <- cbind(pca$scores[, 1:3], cluster$clustering) |> 
      as_tibble() |> 
      rename(Cluster = V4) |> 
      mutate(Cluster = factor(Cluster, ordered = TRUE)) |> 
      sample_frac(sampleSize) |> 
      select(Cluster, everything()) 
  } else {
    dados <- cbind(pca$scores[, 1:3], cluster$clustering) |> 
      as_tibble() |> 
      rename(Cluster = V4) |> 
      sample_frac(sampleSize) |> 
      left_join(
        tabelaLegenda |> 
          select(CLUSTER, LEGENDA),
        by = c("Cluster" = "CLUSTER")
      ) |> 
      select(-Cluster) |> 
      rename(Cluster = LEGENDA) |> 
      select(Cluster, everything()) 
  }
  
  # Gera grafico 3d
  grafico <- plot_ly(
    data = dados,
    x = ~Comp.1,
    y = ~Comp.2,
    z = ~Comp.3,
    color = ~Cluster,
    marker = list(
      size = 3
    ),
    colors = c(
      "#00C200",
      "#FD0100",
      "#095434",
      "#0000FE",
      "#00FFFF",
      "#FE00FC",
      "#FDFF00",
      "#BEBEBE",
      "#000000"
    ) 
  ) |> 
    add_markers() |> 
    layout(
      scene = list(
        xaxis = list(title = "Componente 1"),
        yaxis = list(title = "Componente 2"),
        zaxis = list(title = "Componente 3")
      )
    )
  
  # Retorno da funcao
  return(grafico)
}
####
## Fim
#
