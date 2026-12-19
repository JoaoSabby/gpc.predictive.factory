#' @title Aplicar Hints do Otimizador ao Comando Completo
#'
#' @usage
#' DbHints(query, hints)
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Envolve uma consulta \pkg{dbplyr} já montada em um bloco externo com os hints do
#' otimizador do Oracle Database (CBO), no formato
#' `SELECT /*+ <hints> */ * FROM (<consulta dbplyr>)`, de modo que os hints fiquem no
#' primeiro bloco do comando e valham para o comando inteiro.
#'
#' @details
#' A função deve ser a última etapa da consulta, depois de filtros, junções e
#' agregações. Uma operação \pkg{dplyr} aplicada depois dela cria um novo bloco externo
#' e desloca os hints para dentro do comando.
#'
#' Apenas hints de comando são adequados ao bloco externo, como `PARALLEL(n)` sem
#' tabela, `NO_PARALLEL`, `MONITOR`, `GATHER_PLAN_STATISTICS`, `DYNAMIC_SAMPLING(n)`,
#' `NO_ADAPTIVE_PLAN`, `BIND_AWARE`, `RESULT_CACHE` e `OPT_PARAM(...)`. Hints que citam
#' tabelas (`LEADING`, `USE_HASH(t)`, `PQ_DISTRIBUTE`, `FULL(t)`, `INMEMORY(t)`) não se
#' resolvem nesse bloco, porque as tabelas estão em blocos internos com aliases gerados
#' pelo \pkg{dbplyr}.
#'
#' Quando a consulta é gravada por \code{\link{DbCreateTableMemoryFromQuery}}, os hints
#' são transferidos para o bloco de hints do próprio `CREATE TABLE AS SELECT`, ao lado de
#' `QB_NAME`; um `PARALLEL` informado aqui substitui o grau `nThreadsInsert` daquela
#' função.
#'
#' Se a consulta não usa conexão `ROracle` (acesso pelo DuckDB, com
#' `options(oracle_r = "duckdb_oracle")`), a consulta é devolvida sem alteração: o
#' processamento ocorre no DuckDB, e o Oracle recebe apenas os filtros e as colunas.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(DbHints, prefix = "##", code = FALSE, narrow = TRUE),
#'   "DbHints_fluxo")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.2.0 do projeto, em estágio homologado, em substituição
#' a `DbInjectHint()`, `DbInjectHint_PARALLEL()`, `DbInjectHint_GATHER_PLAN_STATISTICS()`
#' e aos parâmetros de hint de \code{\link{Db}}.
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(DbHints, max_depth = 2, show_imports = "packages",
#'   lines = FALSE), "DbHints_dependencias")`
#'
#' @param query Objeto `tbl_lazy` (\pkg{dbplyr}) com a consulta completa.
#' @param hints Vetor de caracteres com os hints, sem os delimitadores `/*+` e `*/`; os
#'   elementos são unidos por espaço (ex.: `c("PARALLEL(8)", "NO_MONITOR")`).
#'
#' @returns Objeto `tbl_lazy` com a consulta envolvida pelo bloco de hints, na mesma
#'   conexão de `query`; com conexão diferente de `ROracle`, a própria `query`.
#'
#' @seealso \code{\link{Db}}, \code{\link{DbCreateTableMemoryFromQuery}},
#'   \code{\link[dbplyr]{remote_query}}
#'
#' @references
#' Oracle. Oracle Database SQL Language Reference 19c: Comments and Hints.
#' \url{https://docs.oracle.com/en/database/oracle/oracle-database/19/sqlrf/Comments.html}
#'
#' Oracle. Oracle Database SQL Tuning Guide 19c: Influencing the Optimizer.
#' \url{https://docs.oracle.com/en/database/oracle/oracle-database/19/tgsql/influencing-the-optimizer.html}
#'
#' @examples
#' \dontrun{
#' Db("TRANSACOES") |>
#'   filter(IND_VALOR == 1L) |>
#'   semi_join(Db("IM_ML_CLIENTES_VALIDOS"), by = "SEQUENCIA_CLIENTE") |>
#'   DbHints(c("PARALLEL(8)", "NO_MONITOR", "DYNAMIC_SAMPLING(0)"))
#' }
#'
#' @importFrom dbplyr remote_con remote_query sql
#' @importFrom dplyr tbl
#' @export
DbHints <- function(query, hints){

  ## Validacao
  # Exige vetor de caracteres nao vazio
  if(!is.character(hints) || length(hints) == 0L || !any(nzchar(trimws(hints)))){
    stop("O parametro hints deve ser um vetor de caracteres nao vazio.")
  }

  ## Conexao
  # Conexao da consulta; fora do ROracle os hints nao chegam ao otimizador do Oracle
  conexao <- dbplyr::remote_con(query)
  if(!inherits(conexao, "OraConnection")){
    return(query)
  }

  ## Bloco de hints
  # Remove delimitadores informados por engano e une os hints em uma linha
  blocoHints <- gsub("/\\*\\+|\\*/", " ", paste(trimws(hints), collapse = " "))
  blocoHints <- gsub("\\s+", " ", trimws(blocoHints))

  ## Consulta envolvida
  # SQL da consulta dbplyr, sem executar
  sqlConsulta <- as.character(dbplyr::remote_query(query))
  # Bloco externo com os hints; o formato e reconhecido por DbCreateTableMemoryFromQuery
  sqlHints <- paste0("SELECT /*+ ", blocoHints, " */ *\nFROM (\n", sqlConsulta, "\n)")

  ## Retorno
  # Nova referencia preguicosa na mesma conexao
  # Colunas informadas em vars: o dbplyr nao consulta o banco para descobri-las, o que
  # falharia com as referencias a variaveis do bloco PL/SQL (DbBindVariables)
  return(dplyr::tbl(conexao, dbplyr::sql(sqlHints), vars = colnames(query)))
}
####
## Fim
#
