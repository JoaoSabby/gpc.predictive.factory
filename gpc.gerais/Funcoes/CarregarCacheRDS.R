#' Carrega cache RDS
#'
#' @param arquivoRDS 
#'
#' @return
#' @export
#'
#' @examples
CarregarCacheRDS <- function(arquivoRDS){
  
  #### Valida parametros ####
  if(missing("arquivoRDS")){
    ErroParametroNaoInformado("arquivoRDS")
  }
  
  #### Processamento ####
  dados <- readRDS(
    file = arquivoRDS
  ) 
  
  # Retorno da funcao
  return(dados)
}
####
## Fim
#