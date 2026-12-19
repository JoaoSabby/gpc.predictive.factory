#' Verifica se deu erro
#'
#' @param objeto 
#'
#' @return
#' @export
#'
#' @examples
TryErro <- function(objeto){
  
  # Se encontrou erro
  erro <- any(class(objeto) == "try-error")
  
  # Retorno da funcao
  return(erro)
}
####
## Fim
#