#' @title Auditar a Execução de um CTAS no Oracle Database
#'
#' @usage
#' DbAudit(tagId, nomeTabela, query = NULL)
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Coleta o diagnóstico de execução de um comando `CREATE TABLE AS SELECT` (CTAS)
#' executado no Oracle Database e o devolve como um único documento JSON, com um
#' nó por script de auditoria e o texto SQL executado em cada nó. O documento é
#' um item de `steps` do contrato `GENERATE_FEATURE_LINEAGE`.
#'
#' @details
#' A função executa, em sequência, oito scripts de auditoria da pasta `gpc.templates`. Os
#' quatro primeiros localizam o cursor do `INSERT` da carga em `V$SQL` pela tag `tagId`,
#' inserida no comentário `PF_LINEAGE`; os quatro últimos descrevem a tabela criada, pelo
#' nome `nomeTabela`. Os quatro nós do cursor são coletados dentro do bloco PL/SQL da
#' carga, logo após o `INSERT`, e lidos aqui da tabela temporária `PF_AUDIT_SNAPSHOT`,
#' pois o cursor pode sair da `V$SQL` por falta de memória no shared pool antes desta
#' leitura:
#'
#' | Nó | Script | Fonte no Oracle |
#' |---|---|---|
#' | `execution_plan` | `oracle_query_execution_plan.sql` | `DBMS_XPLAN.DISPLAY_CURSOR` |
#' | `cursor_statistics` | `oracle_query_cursor_statistics.sql` | `V$SQL` |
#' | `plan_operations` | `oracle_query_plan_operations.sql` | `V$SQL_PLAN_STATISTICS_ALL` |
#' | `optimizer_environment` | `oracle_query_optimizer_environment.sql` | `V$SQL_OPTIMIZER_ENV` |
#' | `table_attributes` | `oracle_query_table_attributes.sql` | `USER_TABLES`, `USER_OBJECTS` |
#' | `table_columns` | `oracle_query_table_columns.sql` | `USER_TAB_COLUMNS` |
#' | `table_segments` | `oracle_query_table_segments.sql` | `USER_SEGMENTS` |
#' | `inmemory_segments` | `oracle_query_inmemory_segments.sql` | `V$IM_SEGMENTS` |
#'
#' Para cada nó, as etapas são:
#'
#' 1. `TemplateRender()` lê o script e substitui os placeholders `{{tag_id}}` e
#'     `{{table_name}}`.
#' 1. `DBI::dbGetQuery()` executa o script no Oracle pela conexão devolvida por
#'     `ConexaoDB()`.
#' 1. O resultado é lido pela posição da primeira coluna (`[[1]][1]`), pois o
#'     Oracle devolve o alias em maiúsculas (`NODE_CONTENT`).
#' 1. O texto executado é guardado com seu resumo SHA-256, calculado sobre os
#'     bytes UTF-8, e o conteúdo é convertido por `jsonlite::fromJSON()` com
#'     `simplifyVector = FALSE`, de modo que a estrutura JSON do Oracle atravesse
#'     o R sem conversão em data frames.
#'
#' Estrutura do documento devolvido:
#'
#' | Chave | Conteúdo |
#' |---|---|
#' | `tag_id` | valor de `tagId` |
#' | `collected_at` | instante do fim da coleta, em RFC 3339 (fuso `-03:00`) |
#' | `sql_id`, `child_number` | copiados do nó `cursor_statistics` |
#' | `query` | texto renderizado, SHA-256 e parâmetros do template, quando informado |
#' | `node_scripts` | `sql_script` e `sql_sha256` de cada nó |
#' | um nó por script | conteúdo JSON devolvido pelo Oracle |
#'
#' ::: {.callout-warning}
#' **Cursor não localizado:** se um script do cursor retornar zero linhas ou
#' conteúdo nulo, a execução é interrompida com erro que identifica o script e a
#' tag. Isso ocorre quando a tag não corresponde a nenhum CTAS ou quando o cursor
#' já saiu do shared pool. O nó `inmemory_segments` é a exceção: fica nulo quando
#' a população In-Memory ainda não começou, o que é esperado com `PRIORITY NONE`.
#' :::
#'
#' ::: {.callout-note}
#' **Licenciamento e pré-requisitos:** as views consultadas dispensam
#' Diagnostics Pack e Tuning Pack e exigem privilégio de leitura nas views `V$`
#' (ex.: `SELECT_CATALOG_ROLE`). As views `USER_*` não exigem privilégio
#' adicional, pois a tabela é do próprio schema. As linhas e os tempos reais do
#' plano exigem o hint `GATHER_PLAN_STATISTICS` no CTAS.
#' :::
#'
#' @section Funções Chamadas:
#' ```{mermaid}
#' flowchart LR
#'   DbAudit --> TemplateRender
#'   DbAudit --> ConexaoDB
#'   DbAudit --> dbGetQuery
#'   DbAudit --> digest
#'   DbAudit --> fromJSON
#'   DbAudit --> toJSON
#' ```
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(DbAudit, code = FALSE),
#'   "DbAudit_fluxo")`
#'
#' @param tagId Vetor de caracteres de comprimento 1 com o identificador da
#'   lineage inserido no comentário `/* PF_LINEAGE: <tag> */` do `INSERT` da carga
#'   (ex.: `"GPC_PREDICTIVE_OF_INFLOW_IM_ML_CLIENTE_TREINO"`): letras maiúsculas,
#'   dígitos e `_`.
#' @param nomeTabela Vetor de caracteres de comprimento 1 com o nome da tabela
#'   criada pelo CTAS, em maiúsculas.
#' @param query Lista opcional com `query_text`, `query_sha256` e
#'   `template_parameters`, gravada no nó `query` (padrão: `NULL`, sem o nó).
#'
#' @returns Objeto da classe `json` (`jsonlite`), com o documento de auditoria
#'   formatado com indentação. Valores ausentes e nulos são gravados como `null`,
#'   e os números mantêm a precisão original (`digits = NA`).
#'
#' @examples
#' \dontrun{
#' auditoria <- DbAudit(
#'   tagId = "GPC_PREDICTIVE_OF_INFLOW_IM_ML_CLIENTE_TREINO",
#'   nomeTabela = "IM_ML_CLIENTE_TREINO"
#' )
#' }
#'
#' @seealso \code{\link[DBI]{dbGetQuery}}, \code{\link[jsonlite]{fromJSON}},
#'   \code{\link[jsonlite]{toJSON}}, \code{\link[digest]{digest}}
#'
#' @references
#' Oracle. Database PL/SQL Packages and Types Reference 19c: DBMS_XPLAN.
#' \url{https://docs.oracle.com/en/database/oracle/oracle-database/19/arpls/DBMS_XPLAN.html}
#'
#' Oracle. Database Reference 19c: V$SQL.
#' \url{https://docs.oracle.com/en/database/oracle/oracle-database/19/refrn/V-SQL.html}
#'
#' Oracle. Database Reference 19c: V$SQL_PLAN_STATISTICS_ALL.
#' \url{https://docs.oracle.com/en/database/oracle/oracle-database/19/refrn/V-SQL_PLAN_STATISTICS_ALL.html}
#'
#' Oracle. Database Reference 19c: V$SQL_OPTIMIZER_ENV.
#' \url{https://docs.oracle.com/en/database/oracle/oracle-database/19/refrn/V-SQL_OPTIMIZER_ENV.html}
#'
#' Oracle. Database Reference 19c: V$IM_SEGMENTS.
#' \url{https://docs.oracle.com/en/database/oracle/oracle-database/19/refrn/V-IM_SEGMENTS.html}
#'
#' OpenLineage. OpenLineage Specification 2-0-2.
#' \url{https://openlineage.io/spec/2-0-2/OpenLineage.json}
#'
#' @importFrom DBI dbGetQuery
#' @importFrom digest digest
#' @importFrom jsonlite fromJSON toJSON
#'
#' @export
DbAudit <- function(tagId, nomeTabela, query = NULL){

  # Nos auditados; o nome de cada elemento e o nome do no no JSON
  sqlScripts <- c(
    execution_plan = "oracle_query_execution_plan.sql",
    cursor_statistics = "oracle_query_cursor_statistics.sql",
    plan_operations = "oracle_query_plan_operations.sql",
    optimizer_environment = "oracle_query_optimizer_environment.sql",
    table_attributes = "oracle_query_table_attributes.sql",
    table_columns = "oracle_query_table_columns.sql",
    table_segments = "oracle_query_table_segments.sql",
    inmemory_segments = "oracle_query_inmemory_segments.sql"
  )

  # Nos que podem ficar nulos sem interromper a auditoria
  # A populacao In-Memory com PRIORITY NONE ocorre somente no primeiro acesso
  nosOpcionais <- "inmemory_segments"

  # Ordem de execucao: primeiro os nos que leem o cursor do CTAS na v$sql, com o plano
  # (DBMS_XPLAN.DISPLAY_CURSOR) por ultimo entre eles, e depois os nos da tabela; a
  # leitura do plano e as consultas ao dicionario da tabela podem retirar o cursor do
  # CTAS da v$sql (comportamento observado no Oracle 23ai)
  nosCursor <- c("cursor_statistics", "plan_operations", "optimizer_environment", "execution_plan")
  ordemExecucao <- c(nosCursor, setdiff(names(sqlScripts), nosCursor))

  # Executa cada script e guarda o texto executado, o hash e o conteudo
  auditNodes <- mapply(
    FUN = DbAuditNode,
    nodeName = ordemExecucao,
    nodeScript = sqlScripts[ordemExecucao],
    MoreArgs = list(
      tagId = tagId,
      nomeTabela = nomeTabela,
      nosOpcionais = nosOpcionais,
      nosSnapshot = nosCursor
    ),
    SIMPLIFY = FALSE
  )

  # Devolve os nos na ordem documentada
  auditNodes <- auditNodes[names(sqlScripts)]

  # Registra o instante da coleta em RFC 3339 (fuso com dois pontos)
  collectedAt <- stringi::stri_datetime_format(Sys.time(), "yyyy-MM-dd'T'HH:mm:ssxxx")

  # Monta o documento: identificacao, query, scripts e um no por script
  auditDocument <- c(
    list(
      tag_id = tagId,
      collected_at = collectedAt,
      sql_id = auditNodes$cursor_statistics$content$SQL_ID,
      child_number = auditNodes$cursor_statistics$content$CHILD_NUMBER
    ),
    if(!is.null(query)) list(query = query),
    list(node_scripts = lapply(auditNodes, `[[`, "script")),
    lapply(auditNodes, `[[`, "content")
  )

  # Serializa em JSON, preservando nulos e a precisao numerica
  result <- jsonlite::toJSON(
    x = auditDocument,
    auto_unbox = TRUE,
    null = "null",
    na = "null",
    digits = NA,
    pretty = TRUE
  )

  # Retorna o documento de auditoria
  return(result)
}
####
## Fim
#
