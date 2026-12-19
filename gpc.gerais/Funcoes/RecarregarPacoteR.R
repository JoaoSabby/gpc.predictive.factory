#' Recarrega pacotes R
#'
#' @param pacotes Pacotes R para recarga
#'
#' @return
#' @export
#'
#' @examples
RecarregarPacoteR <- function(pacotes){
  
  # Processa pacotes R
  for(pacote in pacotes){
    
    devtools::reload(
      pkg = pkgload::inst(pacote),
      quiet = TRUE
    )
  }
  
  # Funcao sem retorno
  invisible()
}
####
## Fim
#