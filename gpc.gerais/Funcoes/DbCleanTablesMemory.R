#' @title Excluir as Tabelas INMEMORY de um Prefixo
#'
#' @usage
#' DbCleanTablesMemory(prefixoTabelas)
#'
#' @description
#' Localiza as tabelas habilitadas INMEMORY cujo nome começa com o prefixo informado e
#' exclui cada uma com \code{\link{DbDropMemoryTable}}.
#'
#' @details
#' O prefixo recebe `IM_` no início quando ainda não o possui (ex.: `"TMP"` resulta em
#' `"IM_TMP"`). A busca considera `USER_TABLES` e `USER_PART_TABLES`, com o mesmo
#' critério INMEMORY de \code{\link{DbDropMemoryTable}}. O caractere `_` no padrão
#' `LIKE` corresponde a qualquer caractere.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(DbCleanTablesMemory, code = FALSE),
#'   "DbCleanTablesMemory_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(DbCleanTablesMemory, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "DbCleanTablesMemory_dependencias")`
#'
#' @param prefixoTabelas Caractere com o prefixo das tabelas.
#'
#' @returns `TRUE`, invisível.
#'
#' @seealso \code{\link{DbDropMemoryTable}}
#'
#' @references
#' Oracle Database In-Memory Guide 19c.
#' \url{https://docs.oracle.com/en/database/oracle/oracle-database/19/inmem/}
#'
#' @examples
#' \dontrun{
#' DbCleanTablesMemory(prefixoTabelas = "IM_TMP")
#' }
#'
#' @importFrom DBI dbGetQuery
#' @importFrom glue glue
#' @importFrom purrr walk
#' @importFrom stringr str_c str_detect
#' @export
DbCleanTablesMemory <- function(prefixoTabelas){
  
  # Se nao informou prefixoTabelas
  if(missing(prefixoTabelas)){
    ErroParametroNaoInformado("prefixoTabelas")
  }
  
  # Se precisa adicionar "IM_" para compor o prefixo completo
  if(!stringr::str_detect(prefixoTabelas, "^IM_")){
    prefixoTabelas <- stringr::str_c("IM_", prefixoTabelas)
  } 

  # Busca todas as tabelas INMEMORY que iniciam com o prefixo informado
  tabelas <- DBI::dbGetQuery(
    conn = ConexaoDB(),
    statement = glue::glue("
    SELECT TABLE_NAME 
    FROM USER_TABLES 
    WHERE TABLE_NAME LIKE UPPER('{prefixoTabelas}%') 
      AND TABLE_NAME NOT LIKE 'BIN$%'
      AND INMEMORY = 'ENABLED'
    UNION
    SELECT TABLE_NAME 
    FROM USER_PART_TABLES 
    WHERE TABLE_NAME LIKE UPPER('{prefixoTabelas}%') 
      AND TABLE_NAME NOT LIKE 'BIN$%'
      AND DEF_INMEMORY = 'ENABLED'
  ")
  )$TABLE_NAME
  
  # Verifica se o vetor retornou vazio (nenhuma tabela encontrada)
  if(length(tabelas) == 0){
    
    # Retorno invisivel de sucesso
    return(invisible(TRUE))
  }
  
  # Remove cada tabela encontrada; DbDropMemoryTable abre a propria conexao,
  # de modo que apenas o nome da tabela e informado
  purrr::walk(tabelas, function(tabelaAtual) DbDropMemoryTable(nomeTabela = tabelaAtual))
  
  # Retorna sucesso invisivel
  return(invisible(TRUE))
}
####
## Fim
#
