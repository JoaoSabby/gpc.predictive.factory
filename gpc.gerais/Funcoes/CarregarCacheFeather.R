#' Carrega cache Feather
#'
#' @param arquivoCache 
#'
#' @return
#' @export
#'
#' @examples
CarregarCacheFeather <- function(arquivoCache){
  
  #### Valida parametros ####
  if(missing("arquivoCache")){
    ErroParametroNaoInformado("arquivoCache")
  }
  
  #### Processamento ####
  dados <- read_feather(
    path = arquivoCache
  ) |> 
    as_tibble()
  
  # Retorno da funcao
  return(dados)
}
####
## Fim
#
