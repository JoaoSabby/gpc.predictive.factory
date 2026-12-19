#' Carrega cache QS
#'
#' @param arquivoQS
#'
#' @return
#' @export
#'
#' @examples
CarregarCacheQS <- function(arquivoQS){
  
  #### Valida parametros ####
  if(missing("arquivoQS")){
    ErroParametroNaoInformado("arquivoQS")
  }
  
  #### Processamento ####
  dados <- qs2::qs_read(
    file = arquivoQS,
    nthreads = getOption("threads_limit")
  ) 
  
  # Retorno da funcao
  return(dados)
}
####
## Fim
#