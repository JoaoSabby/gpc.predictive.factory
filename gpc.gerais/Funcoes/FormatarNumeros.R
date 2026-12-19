#' Formata numeros para exibicao no padrao brasileiro (milhar com "." e decimal com ",")
#'
#' @param valores Vetor com valores para formatacao
#'
#' @return Valores formatados no padrao brasileiro
#' @export
#'
#' @examples
FormatarNumeros <- function(valores){
  
  # Formata numeros para exibicao no padrao brasileiro (milhar com "." e decimal com ",")
  valoresFormatados <- format(
    x = valores,
    nsmall = 0,
    big.mark = ".",
    decimal.mark = ","
  )
  
  # Retorno da funcao
  return(valoresFormatados)
}
####
## Fim
#