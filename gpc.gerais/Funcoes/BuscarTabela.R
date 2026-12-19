#' Busca tabela pelo nome
#'
#' @param descricao 
#'
#' @return
#' @export
#'
#' @examples
BuscarTabela <- function(descricao){
  
  # Padroniza maiusculo
  descricao <- str_to_upper(descricao)
  
  # Busca dados
  tabelas <- metadadosDatabase$NomesTabelas |> 
    filter(str_detect(Nome, descricao))
  
  # Se nao possui resultados
  if(nrow(tabelas) == 0) {
    return(Msg(red("Nenhuma tabela encontrada")))
  }
  
  # Retorno da funcao
  return(tabelas)
}
####
## Fim
#
