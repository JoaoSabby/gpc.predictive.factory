#' Libera memoria para SO
#'
#' @return
#' @export
#'
#' @examples
LiberarMemoriaSO <- function(){
  invisible(gc(verbose = FALSE, reset = TRUE, full = TRUE))
}
####
## Fim
#