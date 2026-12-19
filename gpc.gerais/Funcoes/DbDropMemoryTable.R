#' @title Excluir uma Tabela INMEMORY do Oracle
#'
#' @usage
#' DbDropMemoryTable(nomeTabela)
#'
#' @description
#' Exclui com `DROP TABLE ... PURGE` uma tabela do esquema do usuário que esteja
#' habilitada para o Oracle Database In-Memory.
#'
#' @details
#' A tabela só é excluída quando consta em `USER_TABLES` com `INMEMORY = 'ENABLED'`
#' ou em `USER_PART_TABLES` com `DEF_INMEMORY = 'ENABLED'`, fora da lixeira (`BIN$`).
#' Essa restrição impede a exclusão acidental de tabelas comuns. O `PURGE` remove a
#' tabela sem passar pela lixeira. Falhas do banco (ex.: tabela bloqueada) geram aviso
#' no console, sem interromper a execução.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(DbDropMemoryTable, code = FALSE),
#'   "DbDropMemoryTable_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(DbDropMemoryTable, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "DbDropMemoryTable_dependencias")`
#'
#' @param nomeTabela Caractere com o nome da tabela; é convertido para maiúsculas.
#'
#' @returns Lógico, invisível: `TRUE` quando a tabela foi excluída; `FALSE` quando não
#'   existe, não está habilitada INMEMORY ou a exclusão falhou.
#'
#' @seealso \code{\link{DbCleanTablesMemory}}, \code{\link{DbCreateTableMemoryFromQuery}}
#'
#' @references
#' Oracle Database In-Memory Guide 19c.
#' \url{https://docs.oracle.com/en/database/oracle/oracle-database/19/inmem/}
#'
#' @examples
#' \dontrun{
#' DbDropMemoryTable("IM_TMP_FEATURES")
#' }
#'
#' @importFrom cli cli_alert_success cli_alert_warning col_black
#' @importFrom DBI dbExecute dbGetQuery
#' @importFrom glue glue
#' @export
DbDropMemoryTable <- function(nomeTabela) {
  
  # Garante que o nome da tabela esteja em maiusculo para bater com o dicionario do Oracle
  nomeTabela <- toupper(nomeTabela)
  
  # Verifica se a tabela existe INMEMORY
  tabelaExiste <- DBI::dbGetQuery(
    conn = ConexaoDB(),
    statement = glue::glue("
      SELECT COUNT(*) AS TABELA_EXISTE FROM (
        SELECT TABLE_NAME 
        FROM USER_TABLES 
        WHERE TABLE_NAME = UPPER('{nomeTabela}') 
          AND TABLE_NAME NOT LIKE 'BIN$%'
          AND INMEMORY = 'ENABLED'
        UNION
        SELECT TABLE_NAME 
        FROM USER_PART_TABLES 
        WHERE TABLE_NAME = UPPER('{nomeTabela}') 
          AND TABLE_NAME NOT LIKE 'BIN$%'
          AND DEF_INMEMORY = 'ENABLED'
      )
   ")
  )$TABELA_EXISTE |> 
    as.logical()
  
  
  # Encerra sem acao quando a tabela nao existe ou nao esta habilitada INMEMORY
  if(!tabelaExiste){
    return(invisible(FALSE))
  }
  
  # Deleta tabela encapsulando no try para capturar eventuais erros de banco (ex: tabela em lock)
  resultadoDrop <- try(
    expr = DBI::dbExecute(
      conn = ConexaoDB(), 
      statement = glue::glue("DROP TABLE {nomeTabela} PURGE")
    ),
    silent = TRUE
  )
  
  # Em caso de falha, emite aviso com a mensagem do banco e retorna FALSE
  if(Erro(resultadoDrop)){
    cli::cli_alert_warning("Falha ao deletar a tabela {nomeTabela}: {conditionMessage(attr(resultadoDrop, 'condition'))}")
    return(invisible(FALSE))
  }
  
  # Mensagem de sucesso
  cli::cli_alert_success(cli::col_black("Tabela {nomeTabela} deletada com sucesso!"))
 
  # Retorna sucesso invisivel
  return(invisible(TRUE))
}
####
## Fim
#
