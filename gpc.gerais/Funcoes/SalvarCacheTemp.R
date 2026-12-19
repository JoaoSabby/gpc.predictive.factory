#' Salva Cache temporario
#'
#' @param dados 
#' @param arquivo 
#'
#' @return
#' @export
#'
#' @examples
SalvarCacheTemp <- function(dados, arquivoCache){
  
  # Salva cache temporario
  SalvarCache(
    dados = dados,
    arquivoCache = str_c(
      parSys$DirDados,
      "gpc.sandbox/CacheTemp/",
      arquivoCache, ".",
      parSys$ExtencaoCache
    )
  )
 
  # Funcao sem retorno
  invisible() 
}
####
## Fim
#