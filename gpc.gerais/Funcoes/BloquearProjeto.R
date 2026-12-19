#' Bloquer alteracoes no projeto
#'
#' @param projeto 
#'
#' @return
#' @export
#'
#' @examples
BloquearProjeto <- function(projeto){
  
  # Libera permissoes
  system(
    str_c("chmod -Rf 550 ", parSys$DirProjetos, projeto)
  ) 
  
  # Funcao sem retorno
  invisible()
}
####
## Fim
#