#' Identifica colunas numericas binarias e converte para logical 
#'
#' @returns
#' @export
#'
#' @examples
CastNumericToLogical <- function(database){
  
  # Carrega pacotes 
  pacman::p_load(collapse, cheapr)
    
  # Busca colunas binarias
  cols_bin <- colnames(database)[
    vapply(
      X = database, 
      FUN = \(x) {allv(x %in_% c(0L, 1L), TRUE)},
      logical(1L),
      USE.NAMES = TRUE
    )
  ]
  
  # Se possui colunas binarias
  if(length(cols_bin) > 0L){
    # Ajusta o data type para logical
    database <- fmutate(database, across(cols_bin, as.logical))
  }
  
  # Retorna com variaveis binarias como logical
  return(database)
}
####
## Fim
# 