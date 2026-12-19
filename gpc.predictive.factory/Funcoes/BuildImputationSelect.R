#' @title Montar a Lista de Seleção com Missing Values Imputation
#'
#' @usage
#' BuildImputationSelect(
#'   tabela,
#'   colunasPreservadas = c("SEQUENCIA_CLIENTE", "TARGET", "EVENT_DATE")
#' )
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Lê os tipos das colunas de uma tabela do catálogo `im` e devolve a lista de seleção
#' SQL que aplica a missing values imputation da Predictive Factory, usada no treino
#' (`PreprocessFeatures()`) e na predição (`PredictModelData()`).
#'
#' @details
#' Regras por tipo de coluna, lido em `duckdb_columns()`:
#'
#' | Tipo DuckDB | Expressão |
#' |---|---|
#' | inteiros, com e sem sinal (`TINYINT` a `UBIGINT`) | `COALESCE(x, 0)` |
#' | `DECIMAL`, `DOUBLE`, `FLOAT` | `ROUND(COALESCE(CAST(x AS DOUBLE), 0), 6)` |
#' | `BOOLEAN` | `COALESCE(CAST(x AS INTEGER), 0)` |
#' | `VARCHAR` e `ENUM` | `COALESCE(CAST(x AS VARCHAR), 'NA')` |
#' | demais (ex.: `DATE`) | `x` |
#'
#' Formalmente, para uma feature numérica \eqn{x} e um cliente \eqn{c},
#' \deqn{\tilde{x}_c = \begin{cases} x_c, & x_c \neq \text{NULL} \\ 0, & x_c = \text{NULL}\end{cases}}
#' e, para uma feature categórica com domínio \eqn{D}, o valor ausente passa a ser a
#' categoria \eqn{\texttt{'NA'} \in D}. A ausência é, em geral, informativa no domínio
#' bancário (ex.: cliente sem produto de crédito), o que justifica a imputação por zero.
#' Como `'NA'` não pertence ao domínio de uma coluna `ENUM`, o valor é convertido em
#' `VARCHAR` antes da imputação, e a coluna resultante passa a ser de texto.
#'
#' As colunas de `colunasPreservadas` são mantidas sem alteração.
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.2.0 do projeto, em estágio homologado.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(BuildImputationSelect, prefix = "##", code = FALSE, narrow = TRUE),
#'   "BuildImputationSelect_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(BuildImputationSelect, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "BuildImputationSelect_dependencias")`
#'
#' @param tabela Nome da tabela no catálogo `im`.
#' @param colunasPreservadas Vetor de caracteres com as colunas mantidas sem imputação.
#'
#' @returns Vetor de caracteres com uma expressão SQL por coluna, já com o alias.
#'
#' @family Modelagem
#'
#' @seealso \code{\link{PreprocessFeatures}}, \code{\link{PredictModelData}}
#'
#' @references
#' Little, R. J. A., & Rubin, D. B. (2019). Statistical Analysis with Missing Data
#' (3rd ed.). Wiley.
#' \url{https://doi.org/10.1002/9781119482260}
#'
#' @examples
#' \dontrun{
#' BuildImputationSelect("HISTORICAL_DATA")
#' }
#'
#' @importFrom DBI dbGetQuery dbQuoteIdentifier
#'
#' @export
BuildImputationSelect <- function(
    tabela,
    colunasPreservadas = c("SEQUENCIA_CLIENTE", "TARGET", "EVENT_DATE")
){
  ## Colunas e tipos
  # Le os tipos da tabela em im
  colunas <- DBI::dbGetQuery(
    conn = DuckdbConnection(),
    statement = DuckdbBindParams("
      SELECT column_name, data_type FROM duckdb_columns()
      WHERE database_name = 'im' AND table_name = ?
      ORDER BY column_index
    ", list(tabela))
  )
  # Nomes das colunas protegidos para SQL e tipos em maiusculas, para a classificacao
  nomeSql <- as.character(DBI::dbQuoteIdentifier(DuckdbConnection(), colunas$column_name))
  tipo <- toupper(colunas$data_type)

  ## Expressoes por tipo
  # Coluna sem alteracao por padrao
  selecao <- nomeSql
  # Inteiros
  inteiro <- grepl("^(TINYINT|SMALLINT|INTEGER|BIGINT|HUGEINT|UTINYINT|USMALLINT|UINTEGER|UBIGINT)$", tipo)
  selecao[inteiro] <- paste0("COALESCE(", nomeSql[inteiro], ", 0) AS ", nomeSql[inteiro])
  # Decimais e ponto flutuante
  decimal <- grepl("^(DECIMAL|DOUBLE|FLOAT|REAL)", tipo)
  selecao[decimal] <- paste0("ROUND(COALESCE(CAST(", nomeSql[decimal], " AS DOUBLE), 0), 6) AS ", nomeSql[decimal])
  # Logicos
  logico <- tipo == "BOOLEAN"
  selecao[logico] <- paste0("COALESCE(CAST(", nomeSql[logico], " AS INTEGER), 0) AS ", nomeSql[logico])
  # Texto
  texto <- tipo == "VARCHAR" | startsWith(tipo, "ENUM")
  selecao[texto] <- paste0("COALESCE(CAST(", nomeSql[texto], " AS VARCHAR), 'NA') AS ", nomeSql[texto])
  # Colunas preservadas
  preservada <- colunas$column_name %in% colunasPreservadas
  selecao[preservada] <- nomeSql[preservada]

  ## Retorno
  # Retorna a lista de selecao
  return(selecao)
}
####
## Fim
#
