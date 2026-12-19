#' Predicao GMDH
#'
#' @param modelo 
#' @param dadosTeste 
#' @param type "probability" ou "class" (default)
#'
#' @return
#' @export
#'
#' @examples
PredictGMDH <- function(dadosTeste, modelo, type = "class"){
  
  # Predicao
  predicao <- predict(
    object = modelo,
    x = dadosTeste |> 
      as.matrix(),
    type = type
  )
  
  # Retorno da funcao
  return(predicao)
}
####
## Fim
#
