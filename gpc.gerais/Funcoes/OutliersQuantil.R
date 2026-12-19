#' Identifica outliers superiores a um quantil
#'
#' @param valores Vetor de valores numericos.
#' @param quantilInicial Default 0.01. Valores menores que o quantil inicial sao definidos como outliers.
#' @param quantilFinal Default 0.99. Valores maiores que o quantil final sao definidos como outliers.
#'
#' @return TRUE para indicar se e outlier e FALSE que nao e outlier. 
#' @export
#'
#' @examples
OutliersQuantil <- function(valores, quantilInicial = 0.01, quantilFinal = 0.99){
  
  #### Valida parametros ####
  if(missing("valores")){
    ErroParametroNaoInformado("valores")
  }
  if(!is.numeric(valores)){
    stop("'valores' deve ser numerico!")
  }
  if(quantilInicial > quantilFinal){
    stop("'quantilInicial' invalido!")
  }
  if(quantilInicial < 0){
    quantilInicial <- 0
    warning("Valor invalido para 'quantilInicial', assumiu '0'")
  }
  if(quantilFinal > 1){
    quantilFinal <- 1
    warning("Valor invalido para 'quantilFinal', assumiu '1'")
  }
  #### Processamento ####
  
  # Valor inicial valido
  valorInicial <- as.double(quantile(valores, quantilInicial, na.rm = TRUE))
  
  # Valor final valido
  valorFinal <- as.double(quantile(valores, quantilFinal, na.rm = TRUE))
  
  # Indica se e ou nao outlier
  outliers <- ifelse(
    test = between(valores, valorInicial, valorFinal),
    yes = FALSE,
    no = TRUE
  ) 
  
  # Retorno da funcao
  return(outliers)
}
####
## Fim
#