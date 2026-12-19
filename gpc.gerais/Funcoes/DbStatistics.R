#'#' @title Extrair Estatísticas Avançadas de Consulta por Tag
#'
#' @usage DbStatistics(dbConnection, tag)
#' 
#' @description Localiza um cursor processado na memória do servidor Oracle utilizando 
#' sua tag de auditoria e extrai o nível máximo de detalhamento do plano de execução.
#' 
#' @details A função realiza uma varredura nas visões dinâmicas de performance do 
#' catálogo do banco (V$SQL) para localizar o identificador único (SQL_ID) atrelado 
#' à tag. Após a identificação, realiza uma chamada paramétrica avançada à biblioteca 
#' DBMS_XPLAN, requerendo o formato 'ADVANCED ALLSTATS LAST'. Este formato consolida 
#' todas as informações possíveis de diagnóstico: tempos de resposta físicos (A-Time), 
#' volumes lidos de disco e buffer cache (Reads e Buffers), detalhamento analítico 
#' de memória alocada para ordenações (OMem/1Mem), seção completa de Information 
#' Predicates (Access e Filter), projeção física das colunas na memória (Projection) 
#' e a lista oculta de Hints internos (Outline Data).
#' 
#' @param dbConnection Objeto instanciado de conexão DBI válida com o Oracle Database.
#' @param tag String com a tag exclusiva utilizada durante a chamada DbInjectAudit.
#' 
#' @return Retorna um data frame (tibble) contendo a árvore completa de performance.
#' 
#' @seealso DBI::dbGetQuery
#' 
#' @references Oracle Database Performance Tuning Guide. Oracle Corporation.
#' 
#' @examples
#' \dontrun{
#'   dfEstatisticas <- DbStatistics(con, "AUDITORIA_VENDAS_COMPLEXA")
#'   cat(dfEstatisticas$PLAN_TABLE_OUTPUT, sep = "\n")
#' }
#' @export
DbStatistics <- function(dbConnection, tag) {
  
  # Definir a consulta ao dicionario de dados para resgatar os ponteiros de execucao
  # O filtro NOT LIKE evita o resgate recursivo da propria instrucao de busca atual
  sqlSearchInfo <- paste0(
    "SELECT sql_id, child_number ",
    "FROM v$sql ",
    "WHERE sql_text LIKE '%/* ", tag, " */%' ",
    "AND sql_text NOT LIKE '%v$sql%' ",
    "ORDER BY last_active_time DESC ",
    "FETCH FIRST 1 ROWS ONLY"
  )
  
  # Submeter a requisicao de pesquisa contra a memoria RAM compartilhada (SGA)
  dfMetadata <- DBI::dbGetQuery(conn = dbConnection, statement = sqlSearchInfo)
  
  # Validar se o motor do banco de dados expurgou ou nunca executou o cursor
  if (nrow(dfMetadata) == 0) {
    stop("Nenhum SQL_ID correspondente a tag foi localizado na memoria do Oracle.")
  }
  
  # Atribuir os enderecos de localizacao fisica as variaveis locais
  sqlId <- dfMetadata$SQL_ID[1]
  childNumber <- dfMetadata$CHILD_NUMBER[1]
  
  # Montar a instrucao de invocacao do pacote nativo de analise textual de planos
  # O parametro ADVANCED ALLSTATS LAST aciona a verbosidade maxima do otimizador
  sqlAdvancedPlan <- paste0(
    "SELECT * FROM TABLE(DBMS_XPLAN.DISPLAY_CURSOR('", 
    sqlId, "', ", childNumber, ", 'ADVANCED ALLSTATS LAST'))"
  )
  
  # Requisitar o bloco textual consolidado gerado pelo gerenciador e alocar no frame
  dfPlanStatistics <- DBI::dbGetQuery(conn = dbConnection, statement = sqlAdvancedPlan)
  
  # Retornar os dados estatisticos processados para apresentacao ao analista
  return(dfPlanStatistics)
}
####
## Fim
# 