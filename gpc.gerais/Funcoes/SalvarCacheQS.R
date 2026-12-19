#' Salvar cache QS
#'
#' @param dados 
#' @param arquivoQS
#'
#' @return
#' @export
#'
#' @examples
SalvarCacheQS <- function(dados, arquivoQS){
  
  # Deleta arquivo
  file.remove(arquivoQS)
  
  # Salva Cache
  Msg(red("Salvando cache dos dados (QS)..."))
  qs2::qs_save(
    object = dados,
    file = arquivoQS,
    compress_level = 12L,
    shuffle = TRUE,
    nthreads = getOption("threads_limit")
  )
  Msg(green("Cache dos dados salvo"))
  
  # Funcao sem retorno
  invisible()
}
####
## Fim
#