#' Monta nome do arquivo para cache
#'
#' @return
#' @export
#'
#' @examples
ArquivoCache <- function(projeto, arquivo, amostra = FALSE, extensao = parSys$ExtencaoCache){
  
  #### Valida parametros ####
  if(missing("projeto")){
    ErroParametroNaoInformado("projeto")
  }
  if(missing("arquivo")){
    ErroParametroNaoInformado("arquivo")
  }
  
  # Arquivo feather
  if(extensao == "feather"){
    arquivoCache <- ArquivoFeather(
      projeto = projeto,
      arquivo = arquivo,
      amostra = amostra
    )
    # Arquivo fst
  } else if(extensao == "fst"){
    arquivoCache <- ArquivoFst(
      projeto = projeto,
      arquivo = arquivo,
      amostra = amostra
    )
    # Arquivo Rdata
  } else if(extensao == "Rdata"){
    arquivoCache <- ArquivoRdata(
      projeto = projeto,
      arquivo = arquivo,
      amostra = amostra
    )
    # Arquivo Rdata
  } else if(extensao == "RDS"){
    arquivoCache <- ArquivoRDS(
      projeto = projeto,
      arquivo = arquivo,
      amostra = amostra
    )
    # Arquivo Rdata
  } else if(extensao == "qs"){
    arquivoCache <- ArquivoQS(
      projeto = projeto,
      arquivo = arquivo,
      amostra = amostra
    )
  } else {
    stop("Extensao de arquivo invalida para cache!")
  }
  
  # Retorno da funcao
  return(arquivoCache)
}
####
## Fim
#