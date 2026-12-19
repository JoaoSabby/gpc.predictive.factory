#' Gera grafico de correlacao dos dados
#'
#' @param dados 
#'
#' @return
#' @export
#'
#' @examples
CriarGraficoCorrelacoes <- function(dados, salvarEmArquivo = NA){
  
  # Extrai as legendas
  legendas <- colnames(dados)
  
  # Cria matriz de correlacao dos dados
  dados %<>%
    as.matrix() |> 
    cor()
  
  # Legendas das correlacoes
  colnames(dados) <- legendas
  
  # Se deve salvar
  if(!is.na(salvarEmArquivo)){
    # Gráfico 2D Cluster
    jpeg(str_c("Resultados/", salvarEmArquivo, ".jpg"), width = 1024, height = 768)
  }
  
  # Cria grafico de correlacoes
  grafico <- corrplot::corrplot(
    corr = dados, 
    method = "color", 
    type = "upper", 
    tl.col = "black", 
    addCoef.col = "black", 
    number.cex = 2,
    tl.cex = 2,
    diag = FALSE
  )
  
  # Se deve salvar
  if(!is.na(salvarEmArquivo)){
    # Exibe o grafico para salvar
    grafico
    dev.off()
    
    # Funcao sem retorno
    return(invisible())
  }
  
  # Retorno da funcao
  return(grafico)
}
####
## Fim
#
