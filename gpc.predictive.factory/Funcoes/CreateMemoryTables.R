#' @title Criar as Tabelas ML_* da Execução no Catálogo im
#'
#' @usage
#' CreateMemoryTables(pipelineBegin)
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Cria no banco em memória (`im`) uma tabela vazia para cada tabela `ML_*` do banco
#' nativo do DuckDB (`dk`), com a mesma estrutura, para receber as publicações da
#' execução.
#'
#' @details
#' As tabelas `ML_*` nascem no Oracle Database e já existem em `dk`, criadas uma única vez
#' por `duckdb_predictive_factory_create_tables_ML.sql`; não há cópia de histórico do
#' Oracle para o DuckDB. Esta função lê o script
#' `duckdb_predictive_factory_create_tables_dk_im.sql`, da pasta
#' `gpc.predictive.factory/Sources`, executa a consulta, que devolve um comando por tabela
#' `dk.ML_*`, e executa cada comando:
#'
#' ```sql
#' CREATE TABLE IF NOT EXISTS im.<TABELA> AS SELECT * FROM dk.<TABELA> WHERE 0 = 1
#' ```
#'
#' O SQL do DuckDB não tem laço procedural; o laço é feito em R, sobre o vetor de
#' comandos. A cláusula `IF NOT EXISTS` preserva as tabelas na retomada de uma execução
#' interrompida, pois os nodes já concluídos não voltam a publicar em `im`. A limpeza de
#' `im` entre execuções de modelos diferentes é feita antes do `tar_make()`, por
#' `CheckExecutionContext_IM()`.
#'
#' É chamada pelo node `tablesInitialized` de `BuildPipelineBegin()`, com `cue` `always`.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(CreateMemoryTables, prefix = "##", code = FALSE,
#'   narrow = TRUE), "CreateMemoryTables_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(CreateMemoryTables, max_depth = 2,
#'   show_imports = "packages", lines = FALSE), "CreateMemoryTables_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.2.0 do projeto, em estágio homologado; substitui
#' `InitializeTables_ML()`.
#'
#' @section Efeitos Colaterais:
#' - cria as tabelas `ML_*` ausentes no catálogo `im`.
#'
#' @param pipelineBegin Resultado do node `pipelineBegin`, usado apenas como dependência
#'   no grafo do `targets`.
#'
#' @returns Vetor de caracteres, invisível, com os comandos executados.
#'
#' @family Fluxo de Dados
#'
#' @seealso \code{\link{CheckExecutionContext_IM}}, \code{\link{DropTables_ML_IM}},
#'   \code{\link{AssignIdentifiers_ML_IM}}, \code{\link{DuckdbConnection}}
#'
#' @references
#' DuckDB Foundation. CREATE TABLE Statement.
#' \url{https://duckdb.org/docs/sql/statements/create_table}
#'
#' Landau, W. M. (2021). The targets R package: a dynamic Make-like function-oriented
#' pipeline toolkit for reproducibility and high-performance computing. Journal of Open
#' Source Software, 6(57), 2959. \url{https://doi.org/10.21105/joss.02959}
#'
#' @examples
#' \dontrun{
#' CreateMemoryTables(pipelineBegin = TRUE)
#' }
#'
#' @importFrom DBI dbGetQuery dbExecute
#' @importFrom purrr walk
#'
#' @export
CreateMemoryTables <- function(pipelineBegin){
  ## Comandos de criacao
  # Script com a consulta que gera um comando por tabela dk.ML_*
  arquivoScript <- file.path(
    Sys.getenv("DirProjetos"), "gpc.predictive.factory", "Sources",
    "duckdb_predictive_factory_create_tables_dk_im.sql"
  )
  # Executa a consulta e obtem os comandos
  comandos <- DBI::dbGetQuery(
    conn = DuckdbConnection(),
    statement = paste(readLines(arquivoScript, warn = FALSE), collapse = "\n")
  )$COMANDO

  ## Criacao das tabelas em im
  # Executa cada comando de criacao
  purrr::walk(
    .x = comandos,
    .f = function(comando){
      DBI::dbExecute(conn = DuckdbConnection(), statement = comando)
    }
  )

  ## Retorno
  # Retorna os comandos executados
  return(invisible(comandos))
}
####
## Fim
#
