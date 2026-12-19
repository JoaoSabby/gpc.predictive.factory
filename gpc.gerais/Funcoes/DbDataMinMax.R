#' Busca data minima e data maxima
#'
#' @returns
#' @export
#'
#' @examples
DbDataMinMax <- function(query){
  query |> 
    summarise(
      DATA_REFERENCIA_MIN = min(DATA_REFERENCIA, na.rm = TRUE),
      DATA_REFERENCIA_MAX = max(DATA_REFERENCIA, na.rm = TRUE)
    )
}
####
## Fim
# 