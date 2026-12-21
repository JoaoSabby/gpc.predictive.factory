#' @title Executar um Script de Auditoria de CTAS e Devolver o Nó
#'
#' @usage
#' DbAuditNode(nodeName, nodeScript, tagId, nomeTabela, nosOpcionais = character(0),
#'   nosSnapshot = character(0))
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Renderiza e executa no Oracle Database um script de auditoria da pasta
#' `gpc.templates` e devolve o texto executado, com seu resumo SHA-256, e o
#' conteúdo JSON do nó. É a etapa unitária de `DbAudit()`.
#'
#' @details
#' O script recebe os placeholders `{{tag_id}}` e `{{table_name}}`; cada script
#' usa apenas o que lhe diz respeito. O resultado esperado é uma linha com uma
#' coluna de conteúdo JSON, lida pela posição (`[[1]][1]`), pois o Oracle devolve
#' o alias em maiúsculas.
#'
#' Quando o resultado é vazio ou nulo:
#'
#' - para nós listados em `nosOpcionais`, o conteúdo é `NULL`;
#' - para os demais, a execução é interrompida com erro que identifica o script e
#'   a tag.
#'
#' O resumo SHA-256 é calculado sobre os bytes UTF-8 do texto executado.
#'
#' @section Funções Chamadas:
#' ```{mermaid}
#' flowchart LR
#'   DbAuditNode --> TemplateRender
#'   DbAuditNode --> ConexaoDB
#'   DbAuditNode --> dbGetQuery
#'   DbAuditNode --> digest
#'   DbAuditNode --> fromJSON
#' ```
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(DbAuditNode, code = FALSE),
#'   "DbAuditNode_fluxo")`
#'
#' @param nodeName Vetor de caracteres de comprimento 1 com o nome do nó no
#'   documento de auditoria (ex.: `"execution_plan"`).
#' @param nodeScript Vetor de caracteres de comprimento 1 com o nome do script,
#'   sem a extensão `.template` (ex.: `"oracle_query_execution_plan.sql"`).
#' @param tagId Vetor de caracteres de comprimento 1 com a tag do comentário
#'   `PF_LINEAGE` do `INSERT` da carga.
#' @param nomeTabela Vetor de caracteres de comprimento 1 com o nome da tabela
#'   criada pelo CTAS.
#' @param nosOpcionais Vetor de caracteres com os nomes dos nós que podem ficar
#'   nulos sem interromper a auditoria (padrão: `character(0)`).
#' @param nosSnapshot Vetor de caracteres com os nomes dos nós já coletados no bloco
#'   PL/SQL da carga, lidos da tabela temporária `PF_AUDIT_SNAPSHOT` em vez de executar
#'   o script (padrão: `character(0)`). O script renderizado continua registrado.
#'
#' @returns Lista com dois elementos: `script`, com `sql_script` e `sql_sha256`,
#'   e `content`, com o conteúdo JSON convertido em lista do R (ou `NULL`).
#'
#' @examples
#' \dontrun{
#' no <- DbAuditNode(
#'   nodeName = "table_columns",
#'   nodeScript = "oracle_query_table_columns.sql",
#'   tagId = "GPC_PREDICTIVE_OF_INFLOW_IM_ML_CLIENTE_TREINO",
#'   nomeTabela = "IM_ML_CLIENTE_TREINO"
#' )
#' }
#'
#' @seealso \code{\link{DbAudit}}, \code{\link{TemplateRender}}
#'
#' @references
#' Oracle Database Reference 19c: Dynamic Performance Views (V$SQL, V$SQL_PLAN).
#' \url{https://docs.oracle.com/en/database/oracle/oracle-database/19/refrn/}
#'
#' National Institute of Standards and Technology (2015). FIPS PUB 180-4: Secure Hash
#' Standard (SHS). \url{https://doi.org/10.6028/NIST.FIPS.180-4}
#'
#' @importFrom DBI dbGetQuery
#' @importFrom digest digest
#' @importFrom jsonlite fromJSON
#'
#' @export
DbAuditNode <- function(nodeName, nodeScript, tagId, nomeTabela, nosOpcionais = character(0),
  nosSnapshot = character(0)){

  # Le o script e substitui os placeholders da tag e da tabela
  sqlScript <- TemplateRender(
    fileTemplate = nodeScript,
    tagsTemplate = list(
      tag_id = tagId,
      tag_table_name = nomeTabela
    )
  )

  # Executa o script no Oracle
  isSnapshot <- nodeName %in% nosSnapshot
  if(!isSnapshot){
    nodeResult <- DBI::dbGetQuery(
      conn = ConexaoDB(),
      statement = sqlScript
    )
  }

  # No coletado no bloco da carga: le o conteudo guardado na PF_AUDIT_SNAPSHOT
  if(isSnapshot){
    nodeResult <- DBI::dbGetQuery(
      conn = ConexaoDB(),
      statement = paste(
        "SELECT NODE_CONTENT FROM PF_AUDIT_SNAPSHOT",
        "WHERE TAG_ID = :1 AND NODE_NAME = :2"
      ),
      data = tibble::tibble(tagId = tagId, nodeName = nodeName)
    )
  }

  # Verifica se o script devolveu conteudo
  semConteudo <- (nrow(nodeResult) == 0L || is.na(nodeResult[[1]][1]))

  # Interrompe quando um no obrigatorio nao tem conteudo
  if(semConteudo && !(nodeName %in% nosOpcionais)){
    stop("Script ", nodeScript, " sem conteudo: cursor da tag ", tagId, " ou tabela ",
         nomeTabela, " nao localizados.")
  }

  # Devolve o script com hash e o conteudo convertido sem simplificacao
  return(list(
    script = list(
      sql_script = as.character(sqlScript),
      sql_sha256 = digest::digest(enc2utf8(as.character(sqlScript)), algo = "sha256", serialize = FALSE)
    ),
    content = if(semConteudo) NULL else jsonlite::fromJSON(nodeResult[[1]][1], simplifyVector = FALSE)
  ))
}
####
## Fim
#
