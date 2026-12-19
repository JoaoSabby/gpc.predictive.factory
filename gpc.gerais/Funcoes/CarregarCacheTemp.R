#' Carrega cache temporario
#'
#' @param arquivoCache 
#'
#' @return
#' @export
#'
#' @examples
CarregarCacheTemp <- function(arquivoCache){
  
  # Busca cache temporario
  dados <- CarregarCache(
    arquivoCache = str_c(
      parSys$DirProjetos,
      "gpc.sandbox/CacheTemp/",
      arquivoCache, ".",
      parSys$ExtencaoCache
    )
  )
  
  # Retorno da funcao
  return(dados)
}
####
## Fim
#