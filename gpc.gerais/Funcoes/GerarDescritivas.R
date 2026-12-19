#' Gera estatisticas descritivas
#'
#' @param tabela 
#'
#' @return
#' @export
#'
#' @examples
GerarDescritivas <- function(tabela){
  
  # Gera estatisticas descritivas
  descritivas <- tabela |> 
    summarise_all(
      list(
        Media = mean,
        Sd = sd,
        PercCoefVar = PercCoefVar,
        IC_Ini = IntervaloConfiancaInicial,
        IC_Fin = IntervaloConfiancaFinal,
        q0 = min,
        q25 = Quantil_25,
        q50 = median,
        q75 = Quantil_75,
        q100 = max
      )
    ) 
  
  # Retorno da funcao
  return(descritivas)
}
####
## Fim
#
