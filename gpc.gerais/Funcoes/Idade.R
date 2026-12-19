#' Calcula anos de idade
#'
#' @return
#' @export
#'
#' @examples
Idade <- function(dataNascimento, dataAtual = Sys.Date()){
  
  # Calcula idade em anos
  idade <- as.integer(interval(ymd(dataNascimento), ymd(dataAtual)) %/% years(1))
  
  # Ajusta idades negativas
  idade[idade < 0] <- NA
  
  # Retorno da funcao
  return(idade)
}
####
## Fim
#