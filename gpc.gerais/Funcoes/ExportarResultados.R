#' Exporta resultados para zip no Shared
#'
#' @return
#' @export
#'
#' @examples
ExportarResultados <- function(projeto){
  
  # Se estiver em sub pasta
  if(str_detect(projeto, "/")){
    nomeProjeto <- str_extract(
      string = projeto,
      pattern = "/.*"
    ) |> 
      str_remove("/")
  } else {
    nomeProjeto <- projeto
  }
  
  destino <- str_c(
    parSys$DirProjetos,
    "Shared/",
    nomeProjeto,
    "/PROJGCUF.",
    nomeProjeto,
    ".zip"
  )
  
  origem <- dir(
    path = str_c(
      parSys$DirProjetos,
      projeto,
      "/Resultados/"
    ),
    pattern = ".*\\.",
    ignore.case = TRUE,
    full.names = TRUE,
    recursive = FALSE
  )
  
  # Elimina arquivo destino
  file.remove(destino)
  
  # Gera exportacao
  zip(
    zipfile = destino,
    files = origem
  )
  
  Msg("Resultados compactados em: ", bold(yellow(underline(destino))))
  
  # Sem retorno
  invisible()
}
####
## Fim
#
