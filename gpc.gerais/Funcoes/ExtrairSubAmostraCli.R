#' Extrair sub amostra de clientes
#'
#' @param dados 
#' @param perc 
#'
#' @return
#' @export
#'
#' @examples
ExtrairSubAmostraCli <- function(dados, qtdClientes = 200){
  
  # Extrair sub amostra de clientes
  dados %<>% 
    semi_join(
      dados |> 
        distinct(Cli) |> 
        sample_n(qtdClientes),
      by = "Cli"
    )
  
  # Retorno da funcao
  return(dados) 
}
####
## Fim
#
