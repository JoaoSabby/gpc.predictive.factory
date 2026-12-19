#' Cria arquivo Rdata com objeto
#'
#' @param dados 
#' @param arquivoRdata 
#'
#' @return
#' @export
#'
#' @examples
CriarRdata <- function(dados, arquivoRdata){
  
  #### Validacao dos parametros ####
  if(missing("dados")){
    ErroParametroNaoInformado("dados")
  }
  
  if(missing("arquivoRdata")){
    ErroParametroNaoInformado("arquivoRdata")
  }
  
  #### Processamento ####
  
  # Salva os dados
  saveRDS(
    object = dados,
    file = arquivoRdata,
    compress = TRUE
  )
  
}
####
## Fim
#