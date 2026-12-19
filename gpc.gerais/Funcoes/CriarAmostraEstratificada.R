#' Cria amostra estratificada
#'
#' @param dados 
#'
#' @return
#' @export
#'
#' @examples
CriarAmostraEstratificada <- function(dados, campoChave = "Cli", fracao = 0.05){
  
  # Amostra estratificada
  dados %<>% 
    semi_join(
      dados |> 
        distinct(!!!syms(campoChave)) |> 
        sample_frac(fracao)
    ) 
  
  # Retorno da funcao
  return(dados)
}
####
## Fim
#
