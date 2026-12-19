#' Monta nome do arquivo fst
#'
#' @param projeto 
#' @param arquivo 
#' @param amostra 
#'
#' @return
#' @export
#'
#' @examples
ArquivoFst <- function(projeto, arquivo, amostra = FALSE){
  
  #### Valida parametros ####
  if(missing("projeto")){
    ErroParametroNaoInformado("projeto")
  }
  if(missing("arquivo")){
    ErroParametroNaoInformado("arquivo")
  }
  
  #### Processamento ####
  
  # Monta pasta
  pasta <- str_c(parSys$DirDados, projeto, "/Cache/")
  
  # Se pasta nao existe cria
  if(!dir.exists(pasta)){
    dir.create(pasta)
  }
  
  # Monta endereco do arquivo 
  arquivoFst <- str_c(
    pasta, 
    arquivo, 
    ifelse(
      test = amostra,
      yes = "_Amostra",
      no = ""
    ),
    ".fst"
  )
  
  # Retorno da funcao
  return(arquivoFst)
}
####
## Fim
#