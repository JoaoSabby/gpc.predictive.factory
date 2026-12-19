#' @title Ler a Matriz do Modelo do DuckDB por Arrow
#'
#' @usage
#' FetchModelMatrix(
#'   tabela,
#'   projectionSql,
#'   condicao = "TRUE",
#'   colunasChave = c("SEQUENCIA_CLIENTE", "TARGET")
#' )
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Executa no DuckDB em memória a projeção das features sobre uma tabela de `im`,
#' filtrada por uma condição, e lê o resultado no R em formato colunar Apache Arrow,
#' separando as features das colunas-chave.
#'
#' @details
#' A consulta executada é
#'
#' ```sql
#' SELECT <colunasChave>, <projectionSql> FROM im.<tabela> WHERE <condicao>
#' ```
#'
#' O resultado é transferido pelo protocolo Arrow (`DBI::dbSendQuery(arrow = TRUE)` e
#' `duckdb::duckdb_fetch_arrow()`), sem conversão linha a linha, e convertido em data
#' frame. A matriz resultante alimenta `xgboost::xgb.DMatrix()` no tuning, no ajuste,
#' na avaliação e na predição.
#'
#' ```{mermaid}
#' flowchart LR
#'   A[(im.SPLIT_SET)] -- "SELECT projection_sql WHERE condicao" --> B[DuckDB]
#'   B -- "Arrow RecordBatch" --> C[R data.frame]
#'   C --> D[xgb.DMatrix]
#' ```
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.2.0 do projeto, em estágio homologado.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(FetchModelMatrix, prefix = "##", code = FALSE, narrow = TRUE),
#'   "FetchModelMatrix_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(FetchModelMatrix, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "FetchModelMatrix_dependencias")`
#'
#' @param tabela Nome da tabela no catálogo `im`.
#' @param projectionSql Lista de seleção das features, em geral o `projection_sql` do
#'   artefato `SELECT_FEATURES_FILTER`.
#' @param condicao Condição SQL de filtro das linhas (padrão: `"TRUE"`).
#' @param colunasChave Colunas devolvidas à parte das features. Colunas ausentes na
#'   tabela são ignoradas.
#'
#' @returns Lista com `features` (data frame das features, na ordem da projeção) e um
#'   elemento por coluna-chave presente (ex.: `SEQUENCIA_CLIENTE`, `TARGET`).
#'
#' @family Modelagem
#'
#' @seealso \code{\link{SelectFeatures}}, \code{\link{TuneModel}},
#'   \code{\link{FitModel}}, \code{\link{PredictModel}}
#'
#' @references
#' Apache Arrow. Columnar Format Specification.
#' \url{https://arrow.apache.org/docs/format/Columnar.html}
#'
#' DuckDB. R Client: Arrow integration.
#' \url{https://duckdb.org/docs/api/r}
#'
#' @examples
#' \dontrun{
#' treino <- FetchModelMatrix(
#'   tabela = "SPLIT_SET",
#'   projectionSql = selectFeaturesFilter$projection_sql,
#'   condicao = "SPLIT_ROLE = 'TRAIN'"
#' )
#' }
#'
#' @importFrom DBI dbClearResult dbGetQuery dbSendQuery
#' @importFrom duckdb duckdb_fetch_arrow
#' @importFrom glue glue
#'
#' @export
FetchModelMatrix <- function(
    tabela,
    projectionSql,
    condicao = "TRUE",
    colunasChave = c("SEQUENCIA_CLIENTE", "TARGET")
){
  ## Colunas-chave presentes na tabela
  # Ignora as ausentes (ex.: TARGET na predicao)
  colunasTabela <- DBI::dbGetQuery(
    conn = DuckdbConnection(),
    statement = DuckdbBindParams("SELECT column_name FROM duckdb_columns() WHERE database_name = 'im' AND table_name = ?", list(tabela))
  )$column_name
  # Mantem apenas as colunas-chave presentes na tabela
  colunasChave <- intersect(colunasChave, colunasTabela)

  ## Consulta com leitura por Arrow
  # Executa a projecao e recebe o resultado colunar
  resultado <- DBI::dbSendQuery(
    conn = DuckdbConnection(),
    statement = glue::glue("
      SELECT {paste(c(colunasChave, projectionSql), collapse = ',\n  ')}
      FROM im.{tabela}
      WHERE {condicao}
    "),
    arrow = TRUE
  )
  # Libera o resultado ao final e converte o lote Arrow em data frame
  on.exit(DBI::dbClearResult(resultado), add = TRUE)
  dados <- as.data.frame(duckdb::duckdb_fetch_arrow(resultado))

  ## Separacao de features e chaves
  # Features na ordem da projecao e cada chave como vetor
  matriz <- c(
    list(features = dados[, setdiff(colnames(dados), colunasChave), drop = FALSE]),
    as.list(dados[, colunasChave, drop = FALSE])
  )

  ## Retorno
  # Retorna a matriz e as chaves
  return(matriz)
}
####
## Fim
#
