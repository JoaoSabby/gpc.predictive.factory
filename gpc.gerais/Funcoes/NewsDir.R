#' Novos arquivos de dados
#'
#' @return
#' @export
#'
#' @examples
NewsDir <- function(caminho = parSys$DirSaidaExratores){
  
  # Novos arquivos
  arquivos <- dir(
    path = caminho,
    pattern = ".*\\.txt$",
    ignore.case = TRUE,
    full.names = TRUE
  ) |> 
    file.info() |> 
    rownames_to_column() |> 
    as_tibble() |> 
    select(rowname, size, mtime) |> 
    rename(
      Arquivo = rowname,
      GB = size,
      Data = mtime
    ) |> 
    mutate(GB = (GB / 1024^3)) |> 
    arrange(desc(Data))
  
  # Retorno da funcao
  return(arquivos)
}
####
## Fim
#
