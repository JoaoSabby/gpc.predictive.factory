#' Calcula contagem distinta aproximada de alta performance
#'
#' @param colName Symbol. Nome da coluna para contagem unica (sem aspas).
#' @return Objeto SQL para execucao no banco.
#' @examples
#' # Conta aproximadamente quantos clientes unicos existem na base
#' tabela |> summarise(qtd = DbApproxCount(IdCliente))
#' @export
DbApproxCount <- function(colName) {
  
  # NSE: Captura o argumento como expressao e converte para texto
  colNameStr <- as_label(enquo(colName))
  
  # Utiliza o algoritmo probabilistico HyperLogLog do Oracle 19c, que consome memoria PGA 
  # constante e e significativamente mais rapido que o COUNT(DISTINCT) exato em grandes volumes.
  querySQL <- glue("APPROX_COUNT_DISTINCT({colNameStr})")
  
  # Converte a string para classe SQL para impedir que o dbplyr escape o comando como texto literal
  querySQL <- sql(querySQL)
  
  # Retorno da funcao
  return(querySQL)
}
####
## Fim
#
