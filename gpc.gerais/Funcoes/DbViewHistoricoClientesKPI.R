#' Monta query com Historico cliente e IND_ATIVO
#'
#' @return
#' @export
#'
#' @examples
DbViewHistoricoClientesKPI <- function(amostra = FALSE){
  
  # Se esta processando amostra
  if(amostra){
    FuncaoDb <- Adb
  } else {
    FuncaoDb <- Db
  }
  
  # Monta query com dados 
  dados <- FuncaoDb("HISTORICO_CLIENTE") |> 
    left_join(
      FuncaoDb("POS_KPI_CLIENTE_PF_MES"),
      by = c("SEQUENCIA_CLIENTE", "DATA_REFERENCIA")
    )
  
  # Retorno da funcao
  return(dados)
}
####
## Fim
#
