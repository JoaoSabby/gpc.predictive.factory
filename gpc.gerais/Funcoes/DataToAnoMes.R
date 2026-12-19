#' Converte data em ano-mes
#'
#' @param datas 
#'
#' @return
#' @export
#'
#' @examples
DataToAnoMes <- function(datas){
  
  # Converte datas
  anoMes <- str_sub(
    string = datas,
    end = 7L
  ) |> 
    factor(
      ordered = TRUE
    )
  
  # Retorno da funcao
  return(anoMes) 
}
####
## Fim
#
