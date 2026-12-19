#' Identifica outliers
#'
#' @param valores 
#'
#' @return
#' @export
#'
#' @examples
Outliers <- function(valores, desvios = 3L){
  
  #### Valida parametros ####
  if(missing("valores")){
    ErroParametroNaoInformado("valores")
  }
  if(!is.numeric(valores)){
    stop("valores deve ser numerico!")
  }
  
  #### Processamento ####
  
  # Media
  media <- mean(valores, na.rm = TRUE)
  
  # Desvio padrao
  desvPadr <- sd(valores, na.rm = TRUE)
  
  # Limite inicial 
  limIni <- media - (desvios * desvPadr)
  
  # Limite final
  limFim <- media + (desvios * desvPadr)
  
  # Indica se e ou nao
  outliers <- ifelse(
    test = (valores < limIni | valores > limFim),
    yes = TRUE,
    no = FALSE
  )
  
  # Retorno da funcao
  return(outliers)
}
####
## Fim
#