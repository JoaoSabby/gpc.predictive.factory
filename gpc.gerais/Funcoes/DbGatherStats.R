#' @title Coletar Estatísticas do Otimizador de uma Tabela
#'
#' @usage
#' DbGatherStats(tableName)
#'
#' @description
#' Executa no Oracle o bloco PL/SQL do template
#' `stats_gather_partition_data_referencia.sql`, que coleta com o pacote `DBMS_STATS`
#' as estatísticas da tabela usadas pelo otimizador (CBO).
#'
#' @details
#' O template é lido da pasta indicada por `R_DIR_TEMPLATE` e renderizado por
#' \code{\link{TemplateRender}} com a tag `tag_table_name`. O conteúdo do bloco
#' (preferências da tabela, particionamento por `DATA_REFERENCIA` e parâmetros da
#' coleta) é definido no template. O SQL gerado é exibido no console antes da
#' execução, e as etapas são acompanhadas por \code{\link[cli]{cli_progress_step}}.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(DbGatherStats, code = FALSE),
#'   "DbGatherStats_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(DbGatherStats, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "DbGatherStats_dependencias")`
#'
#' @param tableName Caractere com o nome físico da tabela.
#'
#' @returns `TRUE`, invisível. A função é chamada pelo efeito colateral.
#'
#' @seealso \code{\link{DbCreateTableMemoryFromQuery}}, \code{\link{TemplateRender}}
#'
#' @references
#' Oracle Database PL/SQL Packages and Types Reference 19c: DBMS_STATS.
#' \url{https://docs.oracle.com/en/database/oracle/oracle-database/19/arpls/DBMS_STATS.html}
#'
#' @examples
#' \dontrun{
#' DbGatherStats("IM_ML_RFM_202601")
#' }
#'
#' @importFrom cli cli_progress_done cli_progress_step
#' @importFrom DBI dbExecute
#' @export
DbGatherStats <- function(tableName){
  
  # Renderiza o bloco PL/SQL de coleta de estatisticas a partir do template
  cli_progress_step("Monta sql")
  instrucaoColeta <- TemplateRender(
    fileTemplate = "stats_gather_partition_data_referencia.sql",
    tagsTemplate = list(
      tag_table_name = tableName
    )
  )
  
  # Exibe o bloco que sera executado
  cat(instrucaoColeta)
  
  # Submete o pacote de instrucoes para processamento no servidor do banco de dados
  cli_progress_step("Inicio do processamento do sql")
  status <- DBI::dbExecute(
    conn      = ConexaoDB(),
    statement = instrucaoColeta
  )
  
  # Conclui o acompanhamento das etapas no console
  cli_progress_step("Processamento concluido")
  cli_progress_done()
  
  # Retorna status ok
  invisible(TRUE)
}
####
## Fim
#
