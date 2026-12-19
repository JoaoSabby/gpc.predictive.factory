#' Carrega cache Feather
#'
#' @param arquivoCache 
#'
#' @return
#' @export
#'
#' @examples
CarregarCache <- function(arquivoCache, showMessage = TRUE){
  
  #### Valida parametros ####
  if(missing("arquivoCache")){
    ErroParametroNaoInformado("arquivoCache")
  }
  
  #### Processamento ####
  
  # Exibe mensagem
  if(showMessage){
    Msg(silver("Carregando arquivo cache: "), silver(arquivoCache))
  }

  # Arquivo QS
  arquivoCacheQS <- str_replace(
    string = arquivoCache, 
    pattern = "\\.[^.]+$", 
    replacement = "\\.qs"
  )
  
  # Se nao existe arquivo de cache
  if(file.exists(arquivoCacheQS)){
    # Assume o padrao qs
    arquivoCache <- arquivoCacheQS
  }
  
  # Se nao existe arquivo de cache
  if(!file.exists(arquivoCache)){
    
    # Exibe mensagem
    if(showMessage){
      Msg(bold(red("Arquivo de cache não encontrado!")))
    }  
    
    # Retorno de objeto
    return(tibble())
  }
  
  # Tempo inicial
  ini <- Sys.time()

  # Se for Lightning Fast Serialization of Data Frames
  if(str_detect(arquivoCache, "\\.fst$")){
    dados <- CarregarCacheFst(
      arquivoCache = arquivoCache
    )
    # R Bindings to the Feather
  } else if(str_detect(arquivoCache, "\\.feather$|\\.Feather$")){
    dados <- CarregarCacheFeather(
      arquivoCache = arquivoCache
    )
    # Rdata
  } else if(str_detect(arquivoCache, "\\.Rdata$")){
    dados <- CarregarCacheRdata(
      arquivoCache = arquivoCache
    )
    # RDS
  } else if(str_detect(arquivoCache, "\\.RDS$")){
    dados <- CarregarCacheRDS(
      arquivoRDS = arquivoCache
    )
    # qs
  } else if(str_detect(arquivoCache, "\\.qs$")){
    dados <- CarregarCacheQS(
      arquivoQS = arquivoCache
    )
  } else {
    stop("Tipo de arquivo de cache nao identificado!")
  }
  
  # Grava os dados na nova versao 
  if(!str_detect(arquivoCache, "\\.qs$")){
    
    # Converte para formato qs
    arquivoCache <- str_replace(
      string = arquivoCache, 
      pattern = "\\.[^.]+$", 
      replacement = "\\.qs"
    )
    
    # Salva no formato novo
    SalvarCacheQS(
      dados = dados,
      arquivoQS = arquivoCache
    )
  }
  
  # Libera memoria SO
  LiberarMemoriaSO()

  # Tempo decorrido para carga
  tempoDecorrido <- Sys.time() - ini
  
  # Unidade do tempo decorrido
  unidadeTempo <- attributes(tempoDecorrido)$units
  
  # Exibe mensagem
  if(showMessage){
    Msg(
      silver("Arquivo cache carregado: "), silver(arquivoCache), 
      silver(" [Tempo: "), silver(round(tempoDecorrido, 2)), " ", silver(unidadeTempo), silver("]")
    )
  }
  
  # Retorno da funcao
  return(dados)
}
####
## Fim
#