#' Destativa o trace de funcoes
#'
#' @return
#' @export
#'
#' @examples
TraceFunctionOff <- function(usuario = Sys.info()["user"]){
  
  # Mensagem de TraceFunction ligado
  Msg(bold(yellow("TraceFunction: ")), bold(red("OFF")))
  
  projeto <- getwd() |> str_sub(22)
  
  file.remove(
    str_c(parSys$DirLog, projeto, "/TraceFunction_", usuario, ".log")
  )
  
  # Cria com default nao ativo
  traceAtivo <<- FALSE
  
  # Funcao sem retorno
  invisible() 
}
####
## Fim
#
