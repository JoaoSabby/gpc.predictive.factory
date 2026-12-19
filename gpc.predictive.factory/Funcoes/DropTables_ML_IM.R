#' @title Remover as Tabelas do DuckDB em Memória
#'
#' @usage
#' DropTables_ML_IM()
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Remove todas as tabelas do catálogo `im` (DuckDB em memória) ao final de uma
#' execução concluída, liberando a memória ocupada pelas publicações provisórias e
#' pelas tabelas de modelagem (`HISTORICAL_DATA`, `DATA_MODEL`, `SPLIT_SET`,
#' `PREDICTION_DATA`).
#'
#' @details
#' É a última etapa de `RunPipeline()`, executada somente após `DeployOracle()`.
#' Quando a execução falha antes dessa etapa, as tabelas permanecem em `im` para
#' diagnóstico e são recriadas por `CreateMemoryTables()` na execução seguinte.
#'
#' As tabelas são listadas em `duckdb_tables()` filtrando `database_name = 'im'`.
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.2.0 do projeto, em estágio homologado.
#'
#' @section Efeitos Colaterais:
#' - remove as tabelas do catálogo `im`.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(DropTables_ML_IM, prefix = "##", code = FALSE, narrow = TRUE),
#'   "DropTables_ML_IM_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(DropTables_ML_IM, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "DropTables_ML_IM_dependencias")`
#'
#' @returns Vetor de caracteres, invisível, com as tabelas removidas.
#'
#' @family Fluxo de Dados
#'
#' @seealso \code{\link{CreateMemoryTables}}, \code{\link{RunPipeline}}
#'
#' @references
#' DuckDB. DROP Statement.
#' \url{https://duckdb.org/docs/sql/statements/drop}
#'
#' @examples
#' \dontrun{
#' DropTables_ML_IM()
#' }
#'
#' @importFrom DBI dbGetQuery dbExecute
#' @importFrom glue glue
#' @importFrom purrr walk
#'
#' @export
DropTables_ML_IM <- function(){
  ## Tabelas do catalogo im
  # Lista as tabelas existentes
  tabelasIm <- DBI::dbGetQuery(
    conn = DuckdbConnection(),
    statement = "SELECT table_name FROM duckdb_tables() WHERE database_name = 'im'"
  )$table_name

  ## Remocao
  # Remove cada tabela
  purrr::walk(tabelasIm, function(tabela){
    DBI::dbExecute(
      conn = DuckdbConnection(),
      statement = glue::glue("DROP TABLE IF EXISTS im.{tabela}")
    )
  })

  ## Retorno
  # Retorna as tabelas removidas
  return(invisible(tabelasIm))
}
####
## Fim
#
