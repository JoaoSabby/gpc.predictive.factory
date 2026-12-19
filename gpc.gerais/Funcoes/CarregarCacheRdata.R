#' Carrega os dados para a analise historica
#'
#' @param arquivoRdata 
#'
#' @return
#' @export
#'
#' @examples
CarregarCacheRdata <- function(arquivoCache){
  
  # Se encontrou o arquivo 
  if(file.exists(arquivoCache)){
    # Carrega os dados
    dados <- get(
      load(
        file = arquivoCache,
        verbose = TRUE
      )
    )
  } else {
    # Inicializa sem dados
    dados <- tibble()
  }
  
  # Retorno da funcao
  return(dados)  
}
####
## Fim
#