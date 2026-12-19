#' Monta nome do arquivo QS
#'
#' @param projeto 
#' @param arquivo 
#' @param amostra 
#'
#' @return
#' @export
#'
#' @examples
ArquivoQS <- function(projeto, arquivo, amostra = FALSE){
  
  #### Valida parametros ####
  if(missing("projeto")){
    ErroParametroNaoInformado("projeto")
  }
  if(missing("arquivo")){
    ErroParametroNaoInformado("arquivo")
  }
  
  #### Processamento ####
  
  # Monta pasta
  # pasta <- str_c(parSys$DirProjetos, projeto, "/Cache/")
  pasta <- str_c(parSys$DirDados, projeto, "/Cache/")
  
  # Se pasta nao existe cria
  if(!dir.exists(pasta)){
    dir.create(pasta)
  }
  
  # Monta endereco do arquivo 
  arquivoQS <- str_c(
    pasta, 
    arquivo, 
    ifelse(
      test = amostra,
      yes = "_Amostra",
      no = ""
    ),
    ".qs"
  )
  
  # Retorno da funcao
  return(arquivoQS)
}
####
## Fim
#