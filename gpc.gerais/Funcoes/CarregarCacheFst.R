#' Carrega cache fst
#'
#' @param arquivoCache 
#'
#' @return
#' @export
#'
#' @examples
CarregarCacheFst <- function(arquivoCache){
  
  #### Valida parametros ####
  if(missing("arquivoCache")){
    ErroParametroNaoInformado("arquivoCache")
  }
  
  #### Processamento ####
  dados <- read_fst(
    path = arquivoCache,
    as.data.table = FALSE
  ) |> 
    as_tibble()
  
  # Retorno da funcao
  return(dados)
}
####
## Fim
#
