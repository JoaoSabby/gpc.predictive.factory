#' Verifica arquivos .csv
#'
#' @param listaArquivos 
#' @param arquivoInconsistencias 
#'
#' @return
#' @export
#'
#' @examples
VerificarArquivosCsv <- function(listaArquivos, arquivoInconsistencias){
  
  #### Valida parametros ####
  if(missing("listaArquivos")){
    ErroParametroNaoInformado("listaArquivos")
  }
  if(missing("arquivoInconsistencias")){
    ErroParametroNaoInformado("arquivoInconsistencias")
  }
  
  #### Processamento ####
  
  # Cria arquivo com inconsistencias
  data.table::fwrite(
    file = arquivoInconsistencias,
    x = tibble(
      LinhaInconsistente = character(),
      Arquivo = character()
    ),
    append = FALSE,
    sep = ";",
    row.names = FALSE,
    col.names = TRUE
  )
  
  # Prepara barra de progressao
  barraProgressao <- progress_bar$new(
    total = length(listaArquivos)
  )
  
  #### Processamento ####

  # Processa arquivos
  for(arquivo in listaArquivos){
    
    # Verifica     
    try(
      expr = {VerificarArquivoCsv(
        arquivo = arquivo,
        arquivoInconsistencias = arquivoInconsistencias
      )},
      silent = TRUE
    )
    
    # Exibe processamento
    barraProgressao$tick()
  }
  
  # Carrega inconsistencias
  inconsistencias <- fread(
    file = arquivoInconsistencias,
    sep = ";",
    header = TRUE
  ) |> 
    as_tibble() |> 
    arrange(Arquivo, LinhaInconsistente)

  # Retorno da funcao
  return(inconsistencias)
}
####
## Fim
#
