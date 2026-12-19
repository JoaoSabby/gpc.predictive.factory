#' Count com percentual a acumulado
#'
#' @param dados 
#' @param ... 
#'
#' @return
#' @export
#'
#' @examples
CountPercAcum <- function(dados, ...){
  
  # Sumariza dados
  sumarizacao <- dados |> 
    count(..., sort = TRUE, name = "Qtd") |> 
    mutate(
      Perc = (Qtd / sum(Qtd) * 100L),
      PercAcum = cumsum(Perc)
    )
  
  # Retorno da funcao
  return(sumarizacao)
}
####
## Fim
#
