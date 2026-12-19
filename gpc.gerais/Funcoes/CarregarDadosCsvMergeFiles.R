#' Carrega multiplos csv em tibble
#'
#' @param arquivosCsv 
#' @param arquivosCsvTratamentoHex 
#'
#' @return
#' @export
#'
#' @examples
CarregarDadosCsvMergeFiles <- function(arquivosCsv, arquivosCsvTratamentoHex = NA){
  
  #### Valida parametros ####
  if(missing("arquivosCsv")){
    ErroParametroNaoInformado("arquivosCsv")
  }
  
  #### Processamento ####
  
  # Libera memoria
  LiberarMemoriaSO()
  
  # Junta arquivos csv
  dados <- arquivosCsv |> 
    map_df(~CarregarDadosCsv(., arquivosCsvTratamentoHex))

  # Libera memoria
  LiberarMemoriaSO()

  # Retorno da funcao
  return(dados)
}
####
## Fim
#
