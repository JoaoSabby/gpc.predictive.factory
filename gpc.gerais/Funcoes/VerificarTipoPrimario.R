#' Verifica o tipo de campo primario
#'
#' @param vetor Vetor de valores para verificar se e numerico ou nao
#'
#' @return TRUE indica que e numerico.
#' @export
#'
#' @examples
VerificarTipoPrimario <- function(vetor){
  
  #### Valida parametros ####
  if(missing("vetor")){
    ErroParametroNaoInformado("vetor")
  }

  # Inicializa o tipo como formato mais amplo
  tipo <- "character"
  
  # Omite os NA
  vetor <- na.omit(vetor)
  
  # Se possui somente numeros
  if(suppressWarnings(!any(is.na(PadronizarNumeric(vetor))))){
    
    if(grepl(",|\\.", vetor[1])){
      # Assume que e do tipo numerico com decimais
      tipo <- "numeric"
    } else {
      # Assume que e do tipo inteiro
      tipo <- "integer"
      
    }
  }

  # Retorna se possui somente numeros
  return(tipo)
}
####
## Fim
#