#' @title Criar um Join Group do Oracle Database In-Memory
#'
#' @usage
#' DbCreateJoinGroup(tableName, tablesJoin, keyJoin)
#'
#' @description
#' Recria um join group In-Memory com a mesma coluna de junção em várias tabelas e força
#' a repopulação dessas tabelas no column store, para que passem a compartilhar o
#' dicionário de compressão.
#'
#' @details
#' Em um join group, as colunas de junção das tabelas usam um dicionário global comum.
#' Na junção \eqn{A \bowtie B}, o hash join compara os códigos do dicionário em vez dos
#' valores, o que dispensa a decodificação e reduz o uso de CPU.
#'
#' Etapas:
#'
#' 1. Remove o join group de mesmo nome, se existir (erros são ignorados).
#' 1. Cria o join group com o comando
#'     `CREATE INMEMORY JOIN GROUP nome (tabela_1(chave), tabela_2(chave), ...)`.
#' 1. Executa `COMMIT`.
#' 1. Força a repopulação de cada tabela com `DBMS_INMEMORY.REPOPULATE` no esquema
#'     `BDQ`, pois o dicionário comum só é aplicado aos dados populados após a criação.
#'
#' Uma falha na criação ou na repopulação interrompe a execução com o comando enviado e
#' a mensagem do banco.
#'
#' @section Funções Chamadas:
#' \code{\link{ConexaoDB}}, \code{\link[DBI]{dbExecute}}.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(DbCreateJoinGroup, code = FALSE),
#'   "DbCreateJoinGroup_fluxo")`
#'
#' @param tableName Caractere com o nome do join group.
#' @param tablesJoin Vetor de caracteres com os nomes físicos das tabelas, no esquema
#'   `BDQ`.
#' @param keyJoin Caractere com o nome da coluna de junção, comum a todas as tabelas.
#'
#' @returns `NULL`, invisível. A função é chamada pelo efeito colateral.
#'
#' @seealso \code{\link{DbCreateTableMemoryFromQuery}}, \code{\link[DBI]{dbExecute}}
#'
#' @references
#' Oracle Database In-Memory Guide 19c: Optimizing Joins with Join Groups.
#' \url{https://docs.oracle.com/en/database/oracle/oracle-database/19/inmem/optimizing-joins-with-join-groups.html}
#'
#' Oracle Database PL/SQL Packages and Types Reference 19c: DBMS_INMEMORY.
#' \url{https://docs.oracle.com/en/database/oracle/oracle-database/19/arpls/DBMS_INMEMORY.html}
#'
#' @examples
#' \dontrun{
#' DbCreateJoinGroup(
#'   tableName = "JG_SEQUENCIA_CLIENTE",
#'   tablesJoin = c("IM_ML_CLIENTE_TREINO", "IM_ML_RFM_TREINO"),
#'   keyJoin = "SEQUENCIA_CLIENTE"
#' )
#' }
#'
#' @importFrom DBI dbExecute
#' @importFrom glue glue
#' @importFrom purrr walk
#' @export
DbCreateJoinGroup <- function(tableName, tablesJoin, keyJoin){
  
  # Elimina o join group de mesmo nome, se existir; o erro de grupo inexistente e ignorado
  try(DBI::dbExecute(ConexaoDB(), glue::glue("DROP INMEMORY JOIN GROUP {tableName}")), silent = TRUE)
  
  # Formata a string de cada elemento do vetor com a respectiva coluna de join
  # Consolida os elementos textuais separados por virgula e quebra de linha
  consolidatedElements <- paste0("   ", tablesJoin, "(", keyJoin, ")", collapse = ",\n")
  
  # Constroi a query DDL utilizando a funcao glue para aplicar a identacao
  query <- glue::glue(
    "CREATE INMEMORY JOIN GROUP {tableName} (\n",
    "{consolidatedElements}\n",
    ")"
  )
  
  # Executa a query montada diretamente no banco de dados via submissao DBI
  tryCatch(
    expr =  dbExecute(
      conn = ConexaoDB(), 
      statement = query
    ), 
    error = function(e) {
      stop(glue("ERRO FATAL em INMEMORY JOIN GROUP {tableName}\n{query}\n\n{e$message}"))
    }
  )  
  
  # Confirma a transacao
  dbExecute(ConexaoDB(), "COMMIT")
  
  # Forca a repopulacao de cada tabela no column store, para que os dados passem a
  # usar o dicionario comum do join group
  purrr::walk(tablesJoin, function(tableJoin){
    
    # Monta query para forcar populacao
    query <- glue::glue("
      BEGIN
        DBMS_INMEMORY.REPOPULATE(
          SCHEMA_NAME => 'BDQ',
          TABLE_NAME  => '{tableJoin}',
          FORCE       => TRUE
        );
      END;
    ")
    
    # Executa a repopulacao e interrompe com o comando e a mensagem do banco em caso de falha
    tryCatch(
      expr =  dbExecute(
        conn = ConexaoDB(), 
        statement = query
      ), 
      error = function(e) {
        stop(glue::glue("ERRO FATAL ao popular INMEMORY {tableJoin}\n{query}\n\n{e$message}"))
      }
    )
  })
  
  # Retorno invisivel (funcao chamada pelo efeito colateral)
  invisible()
}
####
## Fim
# 
