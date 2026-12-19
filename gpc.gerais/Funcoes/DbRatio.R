#' Calcula a representatividade percentual do valor em relacao ao total
#'
#' @param colNumerica Symbol. Coluna de valor (numerador) (sem aspas).
#' @param colParticao Symbol (Opcional). Coluna de agrupamento (sem aspas).
#' @return Objeto SQL para execucao no banco.
#' @examples
#' # Calcula o percentual de vendas de cada registro em relacao ao total da Regiao
#' tabela |> mutate(perc_regiao = DbRatio(ValorVenda, Regiao))
#' @export
DbRatio <- function(colNumerica, colParticao){
  
  # NSE: Captura a coluna numerica
  colNumericaStr <- as_label(enquo(colNumerica))
  
  # Lida com o argumento opcional de particao usando quo_is_null
  quoParticao <- enquo(colParticao)
  particaoSQL <- ""
  
  if(!quo_is_null(quoParticao)) {
    colParticaoStr <- as_label(quoParticao)
    particaoSQL <- str_c("PARTITION BY ", colParticaoStr)
  }
  
  # A funcao analitica RATIO_TO_REPORT calcula o percentual em uma unica passada de leitura (One-Pass),
  # eliminando a necessidade de calcular a soma total previamente.
  querySQL <- glue("RATIO_TO_REPORT({colNumericaStr}) OVER ({particaoSQL})")
  
  # Converte a string para classe SQL para impedir que o dbplyr escape o comando como texto literal
  querySQL <- sql(querySQL)
  
  # Retorno da funcao
  return(querySQL)
}
####
## Fim
#
