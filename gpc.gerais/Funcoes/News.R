#' Novos arquivos de dados
#'
#' @return
#' @export
#'
#' @examples
News <- function(caminho = parSys$DirEntradaExratores){
  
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
    mutate(GB = (GB / 1024^3),
           Data = Arquivo |> str_extract("[0-9]{8}")) |>  ### Alterado 15/05/2025 - acrescentado essa linha para a Data ser a do arquivo
    arrange(Data)
  
  # Retorno da funcao
  return(arquivos)
}
####
## Fim
#
