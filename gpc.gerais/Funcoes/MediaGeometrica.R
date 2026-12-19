#' Calcula media geometrica
#'
#' @param valores 
#'
#' @return
#' @export
#'
#' @examples
MediaGeometrica <- function(taxas){
  
  #### Valida parametros ####
  if(missing("taxas")){
    ErroParametroNaoInformado("taxas")
  }
  
  # Calcula media geometrica
  mediaGeometrica <- (prod(taxas + 1)^(1/length(taxas)) - 1)

  # Retorno da funcao
  return(mediaGeometrica)
}
####
## Fim
#