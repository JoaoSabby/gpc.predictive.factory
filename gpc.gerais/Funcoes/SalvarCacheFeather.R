#' Salvar cache feather
#'
#' @param arquivoCache 
#' @param dados 
#'
#' @return
#' @export
#'
#' @examples
SalvarCacheFeather <- function(dados, arquivoFeather){
  
  # Deleta arquivo
  file.remove(arquivoFeather)
  
  # Salva Cache
  Msg(red("Salvando cache dos dados (feather)..."))
  write_feather(
    x = dados |> 
      as.data.frame(),
    path = arquivoFeather
  )
  Msg(green("Cache dos dados salvo"))
  
  # Funcao sem retorno
  invisible()
}
####
## Fim
#
