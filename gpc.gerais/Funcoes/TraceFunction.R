#' Registra entrada na funcao
#'
#' @param nomeFuncao 
#'
#' @return
#' @export
#'
#' @examples
TraceFunction <- function(nomeFuncao, trace, usuario = Sys.info()["user"]){
  
  projeto <- getwd() |> str_sub(22)
  
  # Grava trace
  write_lines(
    x = str_c(nomeFuncao, ";", trace, ";", Sys.time(), ";", mem_used()),
    path = str_c(parSys$DirLog, projeto, "/TraceFunction_", usuario, ".log"),
    append = TRUE
  )

  # Funcao sem retorno
  invisible()
}
####
## Fim
#
