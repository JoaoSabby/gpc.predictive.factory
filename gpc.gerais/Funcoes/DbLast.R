#' Retorna o valor da ultima linha do grupo baseado na ordenacao
#'
#' @param colName Symbol. Nome da coluna alvo (sem aspas).
#' @param colOrdem Symbol. Coluna de ordenacao temporal (Padrao: Data).
#' @return Objeto SQL para execucao no banco.
#' @examples
#' # Busca o saldo correspondente a maior DataReferencia do grupo
#' tabela |> summarise(final = DbLast(Saldo, DataReferencia))
#' @export
DbLast <- function(colName, colOrdem) {
  
  # NSE: Captura os argumentos como expressoes (simbolos) e converte para texto
  colNameStr <- as_label(enquo(colName))
  colOrdemStr <- as_label(enquo(colOrdem))
  
  # A sintaxe KEEP (DENSE_RANK LAST) e a forma mais eficiente no Oracle para isolar o registro 
  # correspondente a maior data sem realizar self-joins ou subqueries custosas.
  querySQL <- glue('MAX("{colNameStr}") KEEP (DENSE_RANK LAST ORDER BY "{colOrdemStr}")')
  
  # Converte a string para classe SQL para impedir que o dbplyr escape o comando como texto literal
  querySQL <- sql(querySQL)
  
  # Retorno da funcao
  return(querySQL)
}
####
## Fim
#
