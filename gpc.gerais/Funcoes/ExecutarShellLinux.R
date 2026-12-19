#' Executa comando no shell do Linux
#'
#' @param comando 
#'
#' @return
#' @export
#'
#' @examples
ExecutarShellLinux <- function(comando){
  
  MsgTime("Executando: ", yellow(comando))
  
  saida <- system(
    comando,
    intern = TRUE,
    wait = TRUE
  )
  # attr(saida,"status")
  # attr(saida,"errmsg")
  if(!is.null(attr(saida,"status")))
  {
    return(
      c(
        saida, attr(saida,"status"), attr(saida,"errmsg")
      )
    )
  }
  
  invisible()
}