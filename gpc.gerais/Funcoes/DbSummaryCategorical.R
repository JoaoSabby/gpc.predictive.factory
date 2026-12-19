#' @title Sumarização de Variáveis Categóricas em Banco de Dados Oracle
#'
#' @usage DbSummaryCategorical(dbQuery, colunas)
#'
#' @description
#' Realiza o cálculo de estatísticas descritivas e métricas de concentração para
#' atributos categóricos diretamente no SGBD Oracle via tradução SQL (\code{dbplyr}),
#' suportando tabelas agrupadas (\code{group_by}) e não agrupadas.
#'
#' @details
#' A função opera em duas etapas lógicas no plano de execução SQL:
#' \enumerate{
#'   \item \strong{Extração da Moda Estatística}: Invoca a função nativa do Oracle
#'   \code{STATS_MODE} sobre cada atributo em \code{colunas}, respeitando o
#'   particionamento definido em \code{dbQuery}.
#'   \item \strong{Cálculo de Métricas de Concentração e Cardinalidade}: Acopla as
#'   modas calculadas via \emph{equi-join} (\code{left_join}) quando há variáveis de
#'   agrupamento ativas ou via produto cartesiano unitário (\code{cross_join}) em
#'   escopo global, prevenindo o erro \code{ORA-00904} por desambiguação de sufixos.
#' }
#'
#' As métricas computadas incluem:
#' \itemize{
#'   \item \strong{Frequência da Moda (\code{FREQ_MODA})}:
#'   \deqn{f_{m} = \sum_{i=1}^{n} \mathbb{I}(x_i = \hat{M})}
#'   \item \strong{Percentual da Moda (\code{PCT_MODA})}:
#'   \deqn{p_{m} = \frac{f_{m}}{n_{\text{válidos}}} \times 100}
#'   \item \strong{Razão de Variação (\code{VARIATION_RATIO})}:
#'   \deqn{v = 1 - \frac{f_{m}}{n_{\text{válidos}}}}
#'   \item \strong{Densidade de Valores Distintos (\code{DENSIDADE_NDV})}:
#'   Utiliza o algoritmo de hiperloglog do Oracle (\code{APPROX_COUNT_DISTINCT}):
#'   \deqn{d = \frac{\text{NDV}(x)}{N_{\text{total}}}}
#' }
#'
#' @param dbQuery Objeto \code{tbl_sql} (\code{dbplyr}) contendo a conexão e a
#'   consulta estruturada (com ou sem \code{group_by} ativo).
#' @param colunas Vetor de caracteres contendo os nomes das colunas categóricas
#'   a serem sumarizadas.
#'
#' @return Objeto \code{tbl_sql} contendo a consulta preguiçosa (\emph{lazy query})
#'   com as métricas consolidadas por grupo (se aplicável) e por variável.
#'
#' @seealso \code{\link[dplyr]{summarise}}, \code{\link[dplyr]{left_join}},
#'   \code{\link[dbplyr]{sql}}
#'
#' @references
#' Oracle Corporation (2019). \emph{Oracle Database SQL Language Reference, 19c}.
#' Disponível em: \url{https://docs.oracle.com/en/database/oracle/oracle-database/19/sqlrf/STATS_MODE.html}.
#'
#' @examples
#' \dontrun{
#' dbQuery <- tbl(conexaoDB, "DADOS_KPI_MATURIDADE") |>
#'   select(DATA_REFERENCIA, CANAL_DIGITAL, MATURIDADE_MENSAL) |>
#'   group_by(DATA_REFERENCIA)
#'
#' resumoQuery <- DbSummaryCategorical(
#'   dbQuery = dbQuery,
#'   colunas = c("CANAL_DIGITAL", "MATURIDADE_MENSAL")
#' )
#' show_query(resumoQuery)
#' }
#'
#' @export
DbSummaryCategorical <- function(dbQuery, colunas){
  
  # Garante a unicidade do vetor de nomes das colunas alvo de analise
  colunasAlvo <- unique(colunas)
  
  # Extrai os nomes das variaveis de agrupamento ativas no objeto tbl_sql
  variaveisGrupo <- group_vars(dbQuery)
  
  # Recupera a lista de expressoes de metricas universais pre-configuradas
  expressoesBase <- DbSummaryCommon(colunasAlvo)
  
  # Constroi a lista de expressoes simbolicas para calculo da moda via STATS_MODE
  expressoesModa <- map(colunasAlvo, function(col){
    expr(STATS_MODE(!!sym(col)))
  }) |>
    set_names(paste0(colunasAlvo, "ModaAux"))
  
  # Cria a subconsulta agregada contendo as modas por grupo (ou global)
  modasQuery <- dbQuery |>
    summarise(!!!expressoesModa, .groups = "drop")
  
  # Constroi a lista aninhada de expressoes de metricas especificas categoricas
  expressoesCategoricas <- map(colunasAlvo, function(col){
    # Instancia lista de expressoes SQL nativas e traduzidas para o atributo atual
    list(
      # Calcula a frequencia absoluta da categoria modal ignorando valores nulos
      FREQ_MODA = expr(
        sum(ifelse(!!sym(col) == !!sym(paste0(col, "ModaAux")), 1L, 0L), na.rm = TRUE)
      ),
      # Calcula a proporcao percentual da moda sobre o total de registros validos
      PCT_MODA = sql(glue(
        "ROUND(SUM(CASE WHEN \"{col}\" = \"{col}ModaAux\" THEN 1.0 ELSE 0.0 END) / NULLIF(COUNT(\"{col}\"), 0) * 100, 2)"
      )),
      # Calcula o indice de razao de variacao (complemento da proporcao modal)
      VARIATION_RATIO = sql(glue(
        "ROUND(1.0 - (SUM(CASE WHEN \"{col}\" = \"{col}ModaAux\" THEN 1.0 ELSE 0.0 END) / NULLIF(COUNT(\"{col}\"), 0)), 4)"
      )),
      # Calcula a densidade de cardinalidade aproximada sobre o volume total
      DENSIDADE_NDV = sql(glue(
        "ROUND(APPROX_COUNT_DISTINCT(\"{col}\") / NULLIF(COUNT(*), 0), 6)"
      )),
      # Calcula a parcela modal quadratica (proxy de concentracao sobre a moda)
      CONCENTRACAO_HHI = sql(glue(
        "ROUND(POWER(SUM(CASE WHEN \"{col}\" = \"{col}ModaAux\" THEN 1.0 ELSE 0.0 END) / NULLIF(COUNT(\"{col}\"), 0), 2), 4)"
      ))
    ) |>
      # Define a nomenclatura padronizada em caixa alta no formato COLUNA_METRICA
      set_names(function(fn){
        glue("{toupper(col)}_{fn}")
      })
  }) |>
    list_flatten()
  
  # Concatena os vetores de expressoes universais e expressoes categoricas
  todasExpressoes <- c(expressoesBase, expressoesCategoricas)
  
  # Extrai os identificadores nominais de todas as expressoes consolidadas
  nomesIdentificados <- names(todasExpressoes)
  
  # Filtra expressoes unicas e remove entradas com identificadores vazios
  expressoesConsolidadas <- todasExpressoes[
    !duplicated(nomesIdentificados) & nomesIdentificados != ""
  ]
  
  # Verifica se existem chaves de agrupamento ativas na consulta principal
  if(length(variaveisGrupo) > 0L){
    
    # Realiza equijoin explicito pelas chaves de grupo evitando renomeacao .x/.y
    queryAcoplada <- left_join(
      x = dbQuery,
      y = modasQuery,
      by = variaveisGrupo
    )
  } else{
    
    # Realiza produto cartesiano unitario quando nao ha agrupamento ativo
    queryAcoplada <- cross_join(
      x = dbQuery,
      y = modasQuery
    )
  }
  
  # Executa a agregacao final no SGBD mantendo os agrupamentos originais
  summaryQuery <- queryAcoplada |>
    summarise(!!!expressoesConsolidadas)
  
  # Retorna o objeto tbl_sql contendo a arvore sintatica SQL pronta para execucao
  return(summaryQuery)
}