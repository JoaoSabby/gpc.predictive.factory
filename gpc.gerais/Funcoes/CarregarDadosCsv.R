#' Direciona carga dados de arquivoCsv texto
#'
#' @param arquivoCsv 
#' @param arquivosCsvTratamentoHex 
#'
#' @return
#' @export
#'
#' @examples
CarregarDadosCsv <- function(arquivoCsv, arquivosCsvTratamentoHex = NA){
  
  #### Valida parametros ####
  if(missing("arquivoCsv")){
    ErroParametroNaoInformado("arquivoCsv")
  }
  
  # Se deve fazer leitura com tratamento Hexa
  if(arquivoCsv %in% arquivosCsvTratamentoHex){
    
    # Retorna tabela com tratamento Hexadecimal
    return(CarregarDadosCsvHex(arquivoCsv = arquivoCsv))
  } 
  
  # Retorna tabela
  return(CarregarDadosCsvNormal(arquivoCsv = arquivoCsv))
}
####
## Fim
#