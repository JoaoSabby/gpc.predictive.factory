#' @title Injetar Diretrizes de Auditoria em Consultas dbplyr com Tag Automática
#' 
#' @usage DbInjectAudit(query)
#' 
#' @description Altera a estrutura textual da instrução SQL gerada pelo pacote dbplyr
#' para injetar simultaneamente o hint de coleta de estatísticas físicas reais e um 
#' comentário identificador (tag) extraído automaticamente do nome da função chamadora.
#' 
#' @details A automação na geração da tag é realizada inspecionando a pilha de chamadas 
#' (call stack) do R através da função sys.call(). Isso garante que cada função de 
#' encapsulamento injete sua própria assinatura textual na instrução SQL, facilitando 
#' a rastreabilidade na visão V$SQL do Oracle Database sem a necessidade de declaração 
#' estática de strings. Se a função for invocada diretamente do ambiente global de 
#' trabalho, uma tag de contingência padronizada será atribuída à consulta.
#' 
#' @param query Objeto do tipo tbl_lazy construído através das rotinas do pacote dplyr.
#' 
#' @return Retorna o objeto tbl_lazy referenciando a instrução SQL manipulada.
#' 
#' @seealso base::sys.call, dplyr::tbl, dbplyr::remote_query
#' 
#' @references Oracle Database SQL Tuning Guide. Oracle Corporation.
#' 
#' @examples
#' \dontrun{
#'   queryBase <- dplyr::tbl(con, "VENDAS")
#'   queryAuditada <- DbMinhaFuncaoCustomizada(queryBase)
#'   # A tag injetada sera "DBMINHAFUNCAOCUSTOMIZADA"
#' }
#' @export
DbInjectAudit <- function(query) {
  
  # Capturar a chamada da funcao no nivel imediatamente superior da pilha
  parentCall <- sys.call(-1)
  
  # Validar se a funcao foi chamada por outra rotina ou diretamente no console
  if (is.null(parentCall)) {
    callerTag <- "CHAMADA_AMBIENTE_GLOBAL"
  } else {
    # Extrair o nome da funcao chamadora convertendo o primeiro elemento para texto
    callerTag <- as.character(parentCall[[1]])
  }
  
  # Padronizar a tag em letras maiusculas para consistencia no dicionario do Oracle
  callerTag <- toupper(callerTag)
  
  # Extrair a conexao ativa alocada na raiz do objeto lazy
  dbConnection <- query$src$con
  
  # Compilar a query e extrair a sintaxe SQL bruta padronizada
  originalSql <- dbplyr::remote_query(query)
  
  # Realizar o cast do objeto SQL para formato de caracteres padrao
  textSql <- as.character(originalSql)
  
  # Construir o bloco de auditoria contendo o hint estatistico e a tag automatica
  auditBlock <- paste0("/*+ GATHER_PLAN_STATISTICS */ /* ", callerTag, " */")
  
  # Substituir a primeira clausula SELECT agregando o bloco de auditoria formatado
  modifiedSql <- sub(
    pattern = "^(?i)(\\s*SELECT\\s+)", 
    replacement = paste0("\\1", auditBlock, " "), 
    x = textSql,
    perl = TRUE
  )
  
  # Recriar a estrutura do objeto lazy habilitando sua execucao nativa via dbplyr
  finalQuery <- dplyr::tbl(dbConnection, dbplyr::sql(modifiedSql))
  
  # Retornar o novo ponteiro virtual de consulta ao ambiente R
  return(finalQuery)
}
####
## Fim
# 