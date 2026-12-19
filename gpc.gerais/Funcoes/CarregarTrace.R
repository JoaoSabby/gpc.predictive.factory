#' Carrega trace do usuario
#'
#' @return
#' @export
#'
#' @examples
CarregarTrace <- function(usuario = Sys.info()["user"]){
  
  # Carrega trace do usuario
  
  projeto <- getwd() |> str_sub(22)
  
  dadosTrace <- fread(
    file = str_c(parSys$DirLog, projeto, "/TraceFunction_", usuario, ".log"),
    sep = ";"
  ) |> 
    as_tibble() |> 
    transmute(
      Seq = row_number(),
      Script = V1,
      Trace = V2,
      DataHora = ymd_hms(V3),
      MemoriaMB = (V4 / 1024^2)
    ) 
  
  # Retorno da funcao
  return(dadosTrace)
}
####
## Fim
#
