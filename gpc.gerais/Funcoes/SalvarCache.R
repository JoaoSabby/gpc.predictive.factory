#' Salvar cache
#'
#' @param dados 
#' @param arquivoCache 
#'
#' @return
#' @export
#'
#' @examples
SalvarCache <- function(dados, arquivoCache){
  
  #### Valida parametros ####
  if(missing("dados")){
    ErroParametroNaoInformado("dados")
  }
  if(missing("arquivoCache")){
    ErroParametroNaoInformado("arquivoCache")
  }
  
  #### Processamento ####
  
  # Se for Lightning Fast Serialization of Data Frames
  if(str_detect(arquivoCache, "\\.fst$")){
    SalvarCacheFst(
      dados = dados,
      arquivoFst = arquivoCache
    )
    # R Bindings to the Feather
  } else if(str_detect(arquivoCache, "\\.feather$|\\.Feather$")){
    SalvarCacheFeather(
      dados = dados,
      arquivoFeather = arquivoCache
    )
    # Rdata
  } else if(str_detect(arquivoCache, "\\.Rdata$")){
    SalvarCacheRdata(
      dados = dados,
      arquivoRdata = arquivoCache
    )
    # RDS
  } else if(str_detect(arquivoCache, "\\.RDS$")){
    SalvarCacheRDS(
      dados = dados,
      arquivoRDS = arquivoCache
    )
    # RDS
  } else if(str_detect(arquivoCache, "\\.qs$")){
    SalvarCacheQS(
      dados = dados,
      arquivoRDS = arquivoCache
    )
  } else {
    stop("Tipo de arquivo de cache nao identificado!")
  }
  
  # Libera memoria do sistema operacional
  LiberarMemoriaSO()
  
  # Funcao sem retorno
  invisible()
}
####
## Fim
#