#' Title
#'
#' @param dados 
#' @param linha 
#'
#' @return
#' @export
#'
#' @examples
RowToColNames <- function(dados, linha = 1L){
 
  # Extrai linha e seta como nome das colunas
  dados %<>% 
    setNames(
      nm = dados |> 
        dplyr::slice(linha) |> 
        t() |> 
        as_tibble() |> 
        pull()
    ) |> 
    dplyr::slice(-linha)

  # Retorno da funcao
  return(dados) 
} 
####
## Fim
#
  
