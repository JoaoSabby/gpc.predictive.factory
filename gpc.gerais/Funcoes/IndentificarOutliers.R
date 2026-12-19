#' Identifica outliers
#'
#' @param valores 
#'
#' @return
#' @export
#'
#' @examples
IndentificarOutliers <- function(valores){
  
  #### Valida parametros ####
  if(missing("valores")){
    ErroParametroNaoInformado("valores")
  }
  if(!is.numeric(valores)){
    stop("valores deve ser numerico!")
  }

  #### Processamento ####
  
  # Monta tabela com resultado
  resultado <- tibble(
    Valores = valores,
    Outlier = Outliers(valores)
  )
  
  # Retorno da funcao
  return(resultado)
}
####
## Fim
#