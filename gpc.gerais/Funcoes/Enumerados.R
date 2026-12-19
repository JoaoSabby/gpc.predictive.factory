#' Extrai enumerados de uma tabela/campo
#'
#' @param tabelas 
#' @param campos 
#'
#' @return
#' @export
#'
#' @examples
Enumerados <- function(tabelas, campos){
  
  #### Valida parametros ####
  if(missing("tabelas")){
    ErroParametroNaoInformado("tabelas")
  }
  if(missing("campos")){
    ErroParametroNaoInformado("campos")
  }
  
  #### Processamento ####
  
  tabela <- str_c(
    "big",
    tabelas |> 
      tolower() |> 
      str_remove_all("big") 
  )

  campo <- toupper(campos)
  
  # Carrega metadados
  enumerados <- metadadosDatabase$Campos |> 
    filter(
      Tabela %in% tabela,
      str_detect(Campo, campos)
    ) |> 
    select(Tabela, Campo, Enumerados) |> 
    arrange(Tabela, Campo) |> 
    unnest() 
  
  # Retorno da funcao
  return(enumerados)
}
####
## Fim
#
