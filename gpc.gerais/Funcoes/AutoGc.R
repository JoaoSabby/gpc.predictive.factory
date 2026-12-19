#' Auto gc()
#'
#' @return
#' @export
#'
#' @examples
AutoGc <- function(){
  
  Msg(
    yellow("[ Auto gc ]\nCtrl+C para finalizar")
  )
  
  # Auto gc()
  repeat{
    # Processa limpeza 
    gc(
      verbose = FALSE,
      reset = TRUE,
      full = TRUE
    )
    
    # Roda o gc a cada 2 minutos
    Sys.sleep(
      time = 120
    )
  }
  
  # Funcao sem retorno
  invisible() 
}
####
## Fim
#