#' Mensagem com data e hora
#'
#' @param ... 
#' @param tipo 
#'
#' @return
#' @export
#'
#' @examples
MsgTime <- function(..., tipo = "print"){
  
  Msg(Sys.time() |> format("%F %H:%M:%S - "), ..., tipo = tipo)
  
  invisible()
}
####
## Fim
#
