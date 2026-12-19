#' Carregar coordenadas geograficas por CEP
#'
#' @return
#' @export
#'
#' @examples
CarregarCEP_GeoCode <- function(){
  
  # Carrega coordenadas geograficas por CEP
  dados <- fread(
    file = str_c(
      Sys.getenv("DirDados"), "gpc.gerais/Dados/CEP_GeoCode.csv"
    ),
    sep = "|"
  ) |> 
    as_tibble() |> 
    transmute(
      CEP = cep,
      Latitude = as.double(latitude),
      Longitude = as.double(longitude)
    )
  
  # Retorno da funcao
  return(dados) 
}
####
## Fim
#
