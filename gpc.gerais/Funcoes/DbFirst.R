#' Retorna o valor da primeira linha do grupo baseado na ordenacao
#'
#' @param colName Symbol. Nome da coluna alvo (sem aspas).
#' @param colOrdem Symbol. Coluna de ordenacao temporal (Padrao: Data).
#' @return Objeto SQL para execucao no banco.
#' @examples
#' # Busca o saldo inicial correspondente a menor DataReferencia
#' tabela |> summarise(inicial = DbFirst(Saldo, DataReferencia))
#' @export
DbFirst <- function(colName, colOrdem = Data) {
  
  # NSE: Captura os argumentos como expressoes e converte para texto
  colNameStr <- as_label(enquo(colName))
  colOrdemStr <- as_label(enquo(colOrdem))
  
  # Similar ao DbLast, mas foca no inicio do periodo (FIRST). O MIN e usado apenas para 
  # desempatar duplicidades exatas, garantindo determinismo na execucao.
  querySQL <- glue("MIN({colNameStr}) KEEP (DENSE_RANK FIRST ORDER BY {colOrdemStr})")
  
  # Converte a string para classe SQL para impedir que o dbplyr escape o comando como texto literal
  querySQL <- sql(querySQL)
  
  # Retorno da funcao
  return(querySQL)
}
####
## Fim
#
