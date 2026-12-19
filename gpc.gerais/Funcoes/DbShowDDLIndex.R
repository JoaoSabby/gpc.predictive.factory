#' @title
#' Extração de Instruções DDL de Índices no Oracle Database
#'
#' @usage
#' DbShowIndexDDL(nomeTabela)
#'
#' @description
#' Função desenvolvida para extrair exclusivamente a estrutura de linguagem de
#' definição de dados (DDL) de todos os índices associados a uma tabela
#' específica no Oracle Database. A extração preserva a indentação original e
#' inclui os terminadores de instrução SQL.
#'
#' @details
#' A rotina interage com o pacote interno DBMS_METADATA do Oracle Database.
#' Os parâmetros de transformação de sessão são configurados para garantir que
#' o retorno seja formatado (PRETTY = TRUE) e possua o terminador SQL
#' (SQLTERMINATOR = TRUE). A execução itera sobre a visão do dicionário de
#' dados USER_INDEXES para capturar estruturalmente cada índice vinculado ao
#' objeto fornecido. A conexão com o banco de dados é estabelecida de forma
#' estrita pela função ConexaoDB().
#'
#' @param nomeTabela String de caracteres contendo o identificador da tabela alvo.
#'
#' @return
#' Retorna invisivelmente uma string contendo o script DDL completo de todos
#' os índices associados à tabela. A impressão no console é realizada de
#' forma concatenada para preservar as quebras de linha e a hierarquia física.
#'
#' @seealso
#' \code{\link[DBI]{dbGetQuery}}, \code{\link[DBI]{dbExecute}}
#'
#' @references
#' Oracle Database SQL Language Reference: USER_INDEXES.
#' Oracle Database PL/SQL Packages and Types Reference: DBMS_METADATA.
#'
#' @examples
#' \dontrun{
#' scriptIndices <- DbShowDDLIndex("META_CLIENTE")
#' }
#'
#' @export
DbShowDDLIndex <- function(nomeTabela){
  
  # Configura o pacote dbms_metadata para formatar a saida textual com indentacao
  DBI::dbExecute(
    conn = ConexaoDB(),
    statement = "
      BEGIN
        DBMS_METADATA.SET_TRANSFORM_PARAM(DBMS_METADATA.SESSION_TRANSFORM, 'PRETTY', TRUE);
        DBMS_METADATA.SET_TRANSFORM_PARAM(DBMS_METADATA.SESSION_TRANSFORM, 'SQLTERMINATOR', TRUE);
      END;
    "
  )
  
  # Executa a projecao tabular retornando todos os indices vinculados a tabela
  resultadoIndices <- DBI::dbGetQuery(
    conn = ConexaoDB(),
    statement = glue::glue("
      SELECT index_name 
      FROM user_indexes 
      WHERE table_name = '{toupper(nomeTabela)}'
   ")
  )
  
  # Inicializa a string que armazenara o codigo de definicao de dados
  scriptDdlFinal <- ""
  
  # Verifica condicionalmente se o motor relacional retornou registros de indices
  if(nrow(resultadoIndices) == 0){
    # retorna o objeto textual de forma invisivel
    return(invisible(scriptDdlFinal))
  }  
  
  # Itera sequencialmente sobre cada identificador de indice mapeado
  for (i in 1:nrow(resultadoIndices)){
    
    # Extrai a definicao estrutural correspondente ao indice especifico
    resultadoIndiceAtual <- DBI::dbGetQuery(
      conn = ConexaoDB(),
      statement = glue::glue("
          SELECT DBMS_METADATA.GET_DDL('INDEX', '{resultadoIndices$INDEX_NAME[i]}') AS ddl_script FROM DUAL
        ")
    )
    
    # Concatena a string do indice ao corpo do script
    scriptDdlFinal <- paste0(
      scriptDdlFinal, resultadoIndiceAtual$DDL_SCRIPT[1], "\n"
    )
  }
  
  # Imprime a string estruturada no console mantendo a indentacao original
  cat(scriptDdlFinal)
  
  # Retorna o objeto textual de forma invisivel
  invisible(scriptDdlFinal)
}
####
## Fim
# 