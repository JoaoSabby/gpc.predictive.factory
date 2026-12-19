#' Mensagem Yellow
#'
#' @param ... 
#'
#' @return
#' @export
#'
#' @examples
MsgYellow <- function(...){
  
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
  
  cli::cli_text(cli::col_yellow(mensagem))
  
  invisible(mensagem)
}
####
## Fim
#
