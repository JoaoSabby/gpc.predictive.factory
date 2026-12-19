#' @title Monta Lista de Expressões Estatísticas Gerais e de Tabela
#'
#' @description
#' Constrói a lista combinada de expressões de sumarização aplicáveis a qualquer
#' conjunto de dados, incluindo a volumetria total da tabela e as métricas
#' universais de nulabilidade, cardinalidade aproximada e moda para cada coluna.
#'
#' @usage
#' MontarMetricasGerais(colunas)
#'
#' @param colunas Vetor de caracteres com os nomes das colunas a serem avaliadas.
#'
#' @return Lista nomeada contendo as expressões lazy e SQL compiladas.
#'
#' @export
DbSummaryCommon <- function(colunas){
  
  colunasAlvo <- unique(colunas)
  
  # Comum para tabela
  expressoesTabela <- list(
    N_ROWS = expr(n())
  ) |> 
    list_flatten()
  
  # Comum par acoluna
  expressoesColunas <- map(colunasAlvo, function(col){
    list(
      N_NULL        = expr(sum(ifelse(is.na(!!sym(col)), 1L, 0L), na.rm = TRUE)),
      N_DIST_APPROX = expr(APPROX_COUNT_DISTINCT(!!sym(col))),
      MODA          = expr(STATS_MODE(!!sym(col)))
    ) |>
      set_names(function(fn) { glue("{toupper(col)}_{fn}") })
  }) |> 
    list_flatten()
  
  # Une as metricas
  summaryMetrics <- c(expressoesTabela, expressoesColunas)
  
  return(summaryMetrics)
}
####
## Fim
# 