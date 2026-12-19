#' Exibe processamento em estruturas dplyr
#'
#' @param dados 
#' @param mensagem 
#'
#' @return
#' @export
#'
#' @examples
MsgProcessamento <- function(dados = NA, mensagem = NA){
  
  # Se deve exibir mensagem padrao
  if(is.na(mensagem)){
    Msg(paste0("Processando..."))
  } else {
    Msg(crayon::bold(paste0(crayon::silver("Processando: "), crayon::silver(mensagem))))
  }
  
  # Se nao possui retorno
  if(is.na(dados)){
    return(invisible())
  } 
  
  # Retorno da funcao
  return(dados)
}
####
## Fim
#