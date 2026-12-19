#' Edita tempo do tictoc
#'
#' @param ... 
#'
#' @returns
#' @export
#'
#' @examples
Toc <- function(...){
  tictoc::toc(
    func.toc = function(tic, toc, msg, ...){
      crayon::bold(crayon::cyan(prettyunits::pretty_sec(as.numeric(toc) - as.numeric(tic))))
    }
  )
}
####
## Fim
# 