#' @title Sumarização Estatística de Variáveis Contínuas no Oracle via dbplyr
#'
#' @description
#' Monta e aplica uma lista de expressões de agregação estatística para variáveis
#' contínuas em uma consulta remota do dbplyr. Executa o pushdown computacional
#' no Oracle e retorna um novo objeto lazy sem realizar a coleta dos dados.
#'
#' @usage
#' DbSummaryContinuos(dbQuery, colunas)
#'
#' @param dbQuery Objeto de consulta lazy gerado pelo dbplyr.
#' @param colunas Vetor de caracteres contendo os nomes das colunas numéricas.
#'
#' @return Objeto dbplyr com as agregações configuradas no summarise.
#'
#' @export
DbSummaryContinuos <- function(dbQuery, colunas){

  # Garante unicidade dos atributos analisados para evitar processamento duplicado
  colunasAlvo <- unique(colunas)

  # Recupera o bloco de metricas universais de volumetria e integridade
  expressoesBase <- DbSummaryCommon(colunasAlvo)

  # Constrói as expressões analíticas exclusivas para variáveis contínuas
  expressoesContinuas <- map(colunasAlvo, function(col){
	
    list(
      MEDIA           = expr(mean(!!sym(col), na.rm = TRUE)),
      DESVIO_AMOSTRAL = expr(sd(!!sym(col), na.rm = TRUE)),
      DESVIO_POPULACAO = expr(STDDEV_POP(!!sym(col))),
      SOMA_QUADRADOS  = expr(SUM(POWER(!!sym(col), 2))),
      MEDIA_CUBOS     = expr(AVG(POWER(!!sym(col), 3))),
      MEDIA_QUARTA    = expr(AVG(POWER(!!sym(col), 4))),
      P00             = expr(min(!!sym(col), na.rm = TRUE)),
      P01             = sql(glue("PERCENTILE_CONT(0.01) WITHIN GROUP (ORDER BY \"{col}\")")),
      P05             = sql(glue("PERCENTILE_CONT(0.05) WITHIN GROUP (ORDER BY \"{col}\")")),
      P10             = sql(glue("PERCENTILE_CONT(0.10) WITHIN GROUP (ORDER BY \"{col}\")")),
      P25             = sql(glue("PERCENTILE_CONT(0.25) WITHIN GROUP (ORDER BY \"{col}\")")),
      P50             = sql(glue("PERCENTILE_CONT(0.50) WITHIN GROUP (ORDER BY \"{col}\")")),
      P75             = sql(glue("PERCENTILE_CONT(0.75) WITHIN GROUP (ORDER BY \"{col}\")")),
      P90             = sql(glue("PERCENTILE_CONT(0.90) WITHIN GROUP (ORDER BY \"{col}\")")),
      P95             = sql(glue("PERCENTILE_CONT(0.95) WITHIN GROUP (ORDER BY \"{col}\")")),
      P99             = sql(glue("PERCENTILE_CONT(0.99) WITHIN GROUP (ORDER BY \"{col}\")")),
      P100            = expr(max(!!sym(col), na.rm = TRUE))
    ) |>
      set_names(function(fn) { glue("{toupper(col)}_{fn}") })
  }) |> 
    list_flatten()

  # Unifica o catálogo de métricas gerais e específicas
  todasExpressoes <- c(expressoesBase, expressoesContinuas)
  nomesIdentificados <- names(todasExpressoes)

  # Desduplica as projeções para garantir integridade do SQL final
  expressoesConsolidadas <- todasExpressoes[!duplicated(nomesIdentificados) & nomesIdentificados != ""]

  # Aplica o summarise lazy mantendo a consulta no banco
  summaryQuery <- dbQuery |>
    summarise(!!!expressoesConsolidadas)
		
  # Retorno da funcao
	return(summaryQuery)
}
####
## Fim
# 