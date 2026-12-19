#' Mensagem cyan
#'
#' @param ... 
#'
#' @return
#' @export
#'
#' @examples
MsgCyan <- function(...){
  
  argumentos <- list(...)
  
  mensagem <- paste0(
    "\n",
    paste0(
      unlist(argumentos),
      collapse = ""
    ),
    "\n",
    collapse = ""
  )
  
  cli::cli_text(cli::col_cyan(mensagem))
  
  invisible(mensagem)
}
####
## Fim
#
