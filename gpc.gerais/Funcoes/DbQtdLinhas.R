#' Quantidade de registros de uma tabela
#'
#' @param tabela 
#'
#' @return
#' @export
#'
#' @examples
DbQtdLinhas <- function(tabela){
  
  # Retorna a tabela
  qtdLinhas <- Db(tabela) |> 
    summarise(MAX(GPC_ID)) |> 
    collect() |> 
    pull()
  
  # Retorno da funcao
  return(qtdLinhas)
}
####
## Fim
#
