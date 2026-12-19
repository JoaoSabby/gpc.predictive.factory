#' Exibe layout de uma tabela
#'
#' @return
#' @export
#'
#' @examples
Layout <- function(tabela){
  
  #### Valida parametros ####
  if(missing("tabela")){
    ErroParametroNaoInformado("tabela")
  }
  
  #### Processamento ####
  
  tabela <- str_c(
    "big",
    tabela |> 
      tolower() |> 
      str_remove_all("big") 
  )
  
  # Extrai layout da tabela
  dados <- metadadosDatabase$Layouts |> 
    filter(Tabela == tabela) |> 
    select(-Tabela)
  
  # Retorno da funcao
  return(dados)
}
####
## Fim
#
