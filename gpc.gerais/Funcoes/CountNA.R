#' Contabiliza quantidade de NA's por variavel
#'
#' @param dados 
#'
#' @return
#' @export
#'
#' @examples
CountNA <- function(dados){

  # Tabela com percentual de NA's por variavel
  dadosCountNA <- apply(
    X = dados,
    MARGIN = 2L,
    FUN = function(coluna){
      ((1 - (length(na.omit(coluna)) / length(coluna))) * 100L)
    }
  ) |> 
    t() |> 
    t() |> 
    as.data.frame() |> 
    rownames_to_column() |> 
    as_tibble() |> 
    rename(
      Variavel = rowname,
      PercNA = V1
    ) |> 
    arrange(desc(PercNA))

  # Retorno da funcao
  return(dadosCountNA)
}
####
## Fim
#
