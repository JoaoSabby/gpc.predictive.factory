#' Padronizar alfanumericos
#'
#' @param campo 
#'
#' @return
#' @export
#'
#' @examples
PadronizarCampoDataBase <- function(campo){

  #### Validacao dos parametros ####
  if(missing(campo)){
    stop("Parametro campo nao informado!")
  }
  
  #### Processamento ####
  campo %<>% 
    as.character() |> 
    str_squish() |> 
    str_to_upper() |> 
    str_replace_all(
      pattern = " ",
      replacement = "_"
    ) 

  # Retorno da funcao
  return(campo)
}
####
## Fim
#
