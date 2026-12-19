#' @title 
#' Extração de Instruções DDL de Tabelas no Oracle Database
#'
#' @usage
#' DbShowDDL(nomeTabela)
#'
#' @description
#' Função desenvolvida para extrair a estrutura de linguagem de definição de dados
#' (DDL) de uma tabela específica no Oracle Database. A extração preserva a
#' indentação original estrutural e inclui os terminadores de instrução SQL.
#'
#' @details
#' A rotina interage com a package interna DBMS_METADATA do Oracle Database. Os
#' parâmetros de transformação de sessão são configurados para garantir que o
#' retorno seja formatado (PRETTY = TRUE) e que possua o terminador SQL
#' (SQLTERMINATOR = TRUE). A execução é dividida tecnicamente em configuração de
#' ambiente por meio de blocos anônimos PL/SQL e projeção de metadados via tabela
#' DUAL. O padrão estrutural exige a existência de função de conexão instanciada.
#'
#' @param nomeTabela String de caracteres contendo o identificador da tabela alvo.
#'
#' @return
#' Retorna invisivelmente uma string contendo o script DDL completo da tabela
#' solicitada. A impressão no console é realizada de forma concatenada para
#' preservar as quebras de linha e a indentação da estrutura física e lógica.
#'
#' @seealso
#' \code{\link[DBI]{dbGetQuery}}, \code{\link[DBI]{dbExecute}}
#'
#' @references
#' Oracle Database PL/SQL Packages and Types Reference: DBMS_METADATA.
#'
#' @examples
#' \dontrun{
#' scriptGerado <- DbShowDDL("META_CLIENTE")
#' }
#'
#' @export
DbShowDDL <- function(nomeTabela){
  
  # Configura o pacote dbms_metadata para formatar a saida textual com indentacao
  DBI::dbExecute(
    conn = ConexaoDB(),
    statement = "
      BEGIN
        DBMS_METADATA.SET_TRANSFORM_PARAM(DBMS_METADATA.SESSION_TRANSFORM, 'PRETTY', TRUE);
        DBMS_METADATA.SET_TRANSFORM_PARAM(DBMS_METADATA.SESSION_TRANSFORM, 'SQLTERMINATOR', TRUE);
        DBMS_METADATA.SET_TRANSFORM_PARAM(DBMS_METADATA.SESSION_TRANSFORM, 'SEGMENT_ATTRIBUTES', TRUE);
        DBMS_METADATA.SET_TRANSFORM_PARAM(DBMS_METADATA.SESSION_TRANSFORM, 'STORAGE', TRUE);
        DBMS_METADATA.SET_TRANSFORM_PARAM(DBMS_METADATA.SESSION_TRANSFORM, 'TABLESPACE', TRUE);
        DBMS_METADATA.SET_TRANSFORM_PARAM(DBMS_METADATA.SESSION_TRANSFORM, 'CONSTRAINTS', TRUE);
        DBMS_METADATA.SET_TRANSFORM_PARAM(DBMS_METADATA.SESSION_TRANSFORM, 'REF_CONSTRAINTS', TRUE);
      END;
    "
  )
  
  
  # Executa a projecao tabular no banco de dados para extrair o dado em formato textual
  resultadoMetadados <- DBI::dbGetQuery(
    conn = ConexaoDB(),
    statement = glue::glue("
      SELECT DBMS_METADATA.GET_DDL('TABLE', '{toupper(nomeTabela)}') AS ddl_script FROM DUAL
    ")
  )
  
  # Extrai a string contida na primeira posicao do dataframe de resultado projetado
  scriptDdl <- paste0(resultadoMetadados$DDL_SCRIPT[1], "\n")
  
  # Imprime a string estruturada no console mantendo rigorosamente as quebras de linha
  cat(scriptDdl)
  
  # retorna o objeto textual de forma invisivel para possibilitar armazenamento no script
  invisible(scriptDdl)
}
####
## Fim
# 