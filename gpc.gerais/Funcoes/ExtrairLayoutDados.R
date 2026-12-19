#' Exporta Layout para Excel
#'
#' @param dados 
#'
#' @return
#' @export
#'
#' @examples
ExtrairLayoutDados <- function(dados){
  
  # Monta layout
  layout <- tibble(
    Campo = colnames(dados),
    Tipo = sapply(
      X = dados,
      FUN = function(campo){
        tipo <- class(campo)
      },
      simplify = TRUE
    ) |> 
      as.character() |> 
      str_replace_all('c|\\(|\\"|\\)','')
  ) |> 
    mutate(
      Levels = sapply(
        X = dados,
        FUN = function(campo){
          if(is.factor(campo)){
            levels(campo)
          } else if(is.logical(campo)){
            "TRUE, FALSE"
          } else if(is.Date(campo)){
            str_c(c(min(campo), max(campo)), collapse = ", ")
          } else {
            as.character(NA)
          }
        },
        simplify = TRUE
      ) |> 
        as.character() |> 
        str_replace_all('c|\\(|\\"|\\)','')
    ) 
  
  # Funcao sem retorno
  return(layout)
}
####
## Fim
#
