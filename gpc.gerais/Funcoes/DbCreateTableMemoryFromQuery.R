#' @title Criar uma Tabela Oracle In-Memory a partir de uma Query e Auditar a Carga
#'
#' @usage
#' DbCreateTableMemoryFromQuery(
#'   queryConteudo,
#'   nomeTabela,
#'   bindVariables = tibble(),
#'   gatherStats = FALSE,
#'   nThreadsInsert = 4L,
#'   cleanTMP = FALSE,
#'   bindVariablesLiteral = TRUE
#' )
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Cria no Oracle Database uma tabela In-Memory (prefixo `IM_`) e a carrega por
#' `INSERT` direto com bind variables, a partir de uma query `dbplyr` ou de um texto
#' SQL, e devolve a auditoria da carga em JSON. Cada chamada corresponde a uma
#' etapa (`step`) do conteúdo da lineage gravado em `ML_FEATURE_LINEAGE`.
#'
#' @details
#' A função executa, em sequência:
#'
#' 1. Normaliza o nome da tabela em maiúsculas e acrescenta o prefixo `IM_`
#'     quando ausente.
#' 1. Define a cláusula de particionamento conforme as colunas da query:
#'
#' | Colunas presentes | Particionamento |
#' |---|---|
#' | `DATA_REFERENCIA` e `SEQUENCIA_CLIENTE` | range mensal por intervalo, subpartição hash (16) |
#' | só `DATA_REFERENCIA` | range mensal por intervalo |
#' | só `SEQUENCIA_CLIENTE` | hash (16), para partition-wise joins |
#' | nenhuma | sem particionamento |
#'
#' 1. Renderiza o SQL da query `dbplyr` sem executá-lo.
#' 1. Se a query termina em \code{\link{DbHints}}, remove o bloco externo e transfere
#'     os hints para o bloco de hints do `SELECT` da carga; um `PARALLEL` (ou
#'     `NO_PARALLEL`) informado substitui o grau `nThreadsInsert`.
#' 1. Monta as declarações tipadas das variáveis do bloco PL/SQL
#'     (`DbDeclareBindVariable()`), a cláusula `USING` com uma variável por
#'     ocorrência de placeholder, na ordem do texto, e a query da estrutura da tabela,
#'     com os literais no lugar dos placeholders (`DbRenderBindVariables()`).
#' 1. Executa o template `oracle_create_table_inmemory_from_query.sql` por
#'     `DbExecuteTemplate()`. Se a tabela já existe com a mesma estrutura (colunas,
#'     tipos, tamanhos e particionamento), ela é esvaziada por `TRUNCATE`; se não existe
#'     ou mudou, é removida e criada vazia (`CREATE TABLE ... WHERE 1 = 0`). Em seguida,
#'     é carregada por `INSERT /*+ APPEND */ ... USING`, com as bind variables.
#' 1. Coleta a auditoria por `DbAudit()`, que inclui o nó `query` com o texto
#'     renderizado, o resumo SHA-256 e os parâmetros do template. Com
#'     `bindVariablesLiteral = TRUE`, o texto guardado traz os valores das bind
#'     variables como literais; com `FALSE`, traz os placeholders `:nome`.
#' 1. Torna a tabela somente leitura (`ALTER TABLE ... READ ONLY`), depois da
#'     auditoria, pois o `ALTER` invalida o cursor do `INSERT`.
#' 1. Opcionalmente, coleta estatísticas e remove as tabelas temporárias
#'     `IM_TMP*`.
#'
#' A tag do cursor é fixa para cada lineage: o nome da pasta base do projeto
#' (`basename(getwd())`, por exemplo `gpc.predictive.of_inflow`) seguido do nome da
#' tabela, em maiúsculas e com os caracteres fora de `A-Z`, `0-9` e `_` trocados por
#' `_` (por exemplo, `GPC_PREDICTIVE_OF_INFLOW_IM_ML_CLIENTE_TREINO`). Ela vai no
#' comentário `/* PF_LINEAGE: <tag> */` do `INSERT`, que identifica os SQLs das
#' lineages em `V$SQL`. O `SELECT` da carga recebe ainda o hint `QB_NAME(PF_LINEAGE)`,
#' nome fixo que marca toda carga de lineage no hint report e no outline do plano (o
#' Oracle funde os blocos e `V$SQL_PLAN.QBLOCK_NAME` traz outro nome; para localizar a
#' carga, vale a tag do comentário). O
#' Oracle recusa nomes de query block com mais de 20 caracteres (`hinted query block name
#' is too long`), o que impede pôr a tag completa no hint.
#'
#' ::: {.callout-note}
#' **Bind variables:** cada `DbBindVariables("nome")` da query vira o placeholder
#' `:nome`, associado no `INSERT` à variável do bloco PL/SQL com o valor da coluna
#' `nome` de `bindVariables`. O texto enviado ao Oracle não contém as datas, e o
#' resumo `query_sha256` é comparável entre gerações da mesma lineage. A remoção e a
#' criação da tabela invalidam o cursor, que passa por novo hard parse a cada
#' execução; o `CREATE TABLE` da estrutura recebe os literais, pois DDL não aceita
#' bind variable (ORA-01027).
#' :::
#'
#' ::: {.callout-warning}
#' **Particionamento e query em texto:** quando `queryConteudo` é texto, as
#' colunas não são conhecidas antes da execução e a tabela é criada sem
#' particionamento.
#' :::
#'
#' @section Funções Chamadas:
#' ```{mermaid}
#' flowchart LR
#'   DbCreateTableMemoryFromQuery --> DbDeclareBindVariable
#'   DbCreateTableMemoryFromQuery --> DbRenderBindVariables
#'   DbCreateTableMemoryFromQuery --> DbExecuteTemplate
#'   DbCreateTableMemoryFromQuery --> DbAudit
#'   DbCreateTableMemoryFromQuery --> DbGatherStats
#'   DbCreateTableMemoryFromQuery --> DbCleanTablesMemory
#' ```
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(DbCreateTableMemoryFromQuery, code = FALSE),
#'   "DbCreateTableMemoryFromQuery_fluxo")`
#'
#' @param queryConteudo Query `dbplyr` (`tbl_lazy`) ou vetor de caracteres de
#'   comprimento 1 com o SQL da tabela.
#' @param nomeTabela Vetor de caracteres de comprimento 1 com o nome da tabela; o
#'   prefixo `IM_` é acrescentado quando ausente.
#' @param bindVariables `tibble` de uma linha, com uma coluna por variável usada
#'   na query por `DbBindVariables()` (padrão: `tibble()`, sem variáveis).
#' @param gatherStats Valor lógico; quando `TRUE`, coleta estatísticas da tabela
#'   por `DbGatherStats()` (padrão: `FALSE`).
#' @param nThreadsInsert Inteiro com o grau de paralelismo do `SELECT` da carga
#'   (padrão: `4L`), substituído por um `PARALLEL` vindo de \code{\link{DbHints}}.
#' @param cleanTMP Valor lógico; quando `TRUE` e a tabela não é temporária, remove
#'   da memória as tabelas com prefixo `IM_TMP` (padrão: `FALSE`).
#' @param bindVariablesLiteral Valor lógico; quando `TRUE`, o SQL guardado na
#'   auditoria (`query_text`) traz os valores das bind variables como literais; quando
#'   `FALSE`, traz os placeholders `:nome` (padrão: `TRUE`). A carga usa as bind
#'   variables nos dois casos.
#'
#' @returns Retorna invisivelmente um objeto da classe `json` (`jsonlite`) com a
#'   auditoria da carga, no formato de um item de `steps` do contrato
#'   `GENERATE_FEATURE_LINEAGE`.
#'
#' @examples
#' \dontrun{
#' bindVariables <- tibble::tibble(dataFeatures = as.Date("2026-08-01"))
#'
#' etapa <- Db("CLIENTE") |>
#'   dplyr::select(SEQUENCIA_CLIENTE, SEXO) |>
#'   DbCreateTableMemoryFromQuery(
#'     nomeTabela = "IM_ML_CLIENTE_TREINO",
#'     bindVariables = bindVariables
#'   )
#' }
#'
#' @seealso `DbDeclareBindVariable()`, `DbBindVariables()`, `DbAudit()`,
#'   `DbExecuteTemplate()`
#'
#' @references
#' Oracle. Database SQL Language Reference 19c: CREATE TABLE.
#' \url{https://docs.oracle.com/en/database/oracle/oracle-database/19/sqlrf/CREATE-TABLE.html}
#'
#' Oracle. Database In-Memory Guide 19c.
#' \url{https://docs.oracle.com/en/database/oracle/oracle-database/19/inmem/index.html}
#'
#' Oracle. Database VLDB and Partitioning Guide 19c: Partition-Wise Operations.
#' \url{https://docs.oracle.com/en/database/oracle/oracle-database/19/vldbg/partition-wise-operations.html}
#'
#' @importFrom cli cli_progress_done cli_progress_step col_black
#' @importFrom DBI dbExecute
#' @importFrom dbplyr sql_render
#' @importFrom digest digest
#' @importFrom glue glue
#' @importFrom stringr str_c str_detect
#'
#' @export
DbCreateTableMemoryFromQuery <- function(
    queryConteudo,
    nomeTabela,
    bindVariables = tibble(),
    gatherStats = FALSE,
    nThreadsInsert = 4L,
    cleanTMP = FALSE,
    bindVariablesLiteral = TRUE
){

  # Nome da tabela em maiusculas
  nomeTabela <- toupper(nomeTabela)

  # Acrescenta o prefixo IM_ quando ausente
  if(!stringr::str_detect(nomeTabela, "^IM_")){
    nomeTabela <- glue::glue("IM_{nomeTabela}")
  }

  # Colunas da query, em maiusculas
  # Para query em texto, as colunas nao sao conhecidas antes da execucao
  colunasQuery <- toupper(colnames(queryConteudo))

  # Mensagem de progresso da execucao
  processID <- cli::cli_progress_step(
    msg = cli::col_black("Construindo tabela Oracle in-memory {nomeTabela}"),
    msg_done = cli::col_black("Tabela Oracle in-memory {nomeTabela} criada com sucesso"),
    msg_failed = "Erro ao criar tabela Oracle in-memory {nomeTabela}"
  )

  # Verifica se a query possui DATA_REFERENCIA
  possui_DATA_REFERENCIA <- ("DATA_REFERENCIA" %in% colunasQuery)

  # Verifica se a query possui SEQUENCIA_CLIENTE
  possui_SEQUENCIA_CLIENTE <- ("SEQUENCIA_CLIENTE" %in% colunasQuery)

  # Clausula de particionamento conforme as colunas da query
  # Com DATA_REFERENCIA e SEQUENCIA_CLIENTE: range mensal e subparticao hash
  # O tipo de particionamento, como em USER_PART_TABLES, entra no teste de estrutura
  tipoParticao <- "NONE"
  if(possui_DATA_REFERENCIA && possui_SEQUENCIA_CLIENTE){
    tipoParticao <- "RANGE-HASH"
    clausulaParticao <- glue::glue("
      PARTITION BY RANGE (DATA_REFERENCIA) INTERVAL (NUMTOYMINTERVAL(1, 'MONTH'))
      SUBPARTITION BY HASH (SEQUENCIA_CLIENTE) SUBPARTITIONS 16 (
        PARTITION P_{nomeTabela}_DATA_REFERENCIA_LEGACY VALUES LESS THAN (TO_DATE('2000-01-01', 'YYYY-MM-DD'))
      )
    ")

  # Somente DATA_REFERENCIA: range mensal por intervalo
  } else if(possui_DATA_REFERENCIA){
    tipoParticao <- "RANGE-NONE"
    clausulaParticao <- glue::glue("
      PARTITION BY RANGE (DATA_REFERENCIA) INTERVAL (NUMTOYMINTERVAL(1, 'MONTH')) (
        PARTITION P_INICIAL VALUES LESS THAN (TO_DATE('2000-01-01', 'YYYY-MM-DD'))
      )
    ")

  # Somente SEQUENCIA_CLIENTE: hash, para partition-wise joins
  } else if(possui_SEQUENCIA_CLIENTE){
    tipoParticao <- "HASH-NONE"
    clausulaParticao <- "PARTITION BY HASH (SEQUENCIA_CLIENTE) PARTITIONS 16"

  # Sem as colunas de particionamento
  } else {
    clausulaParticao <- character(1L)
  }

  # Renderiza o SQL da query dbplyr sem executar
  if(!is.character(queryConteudo)){
    queryConteudo <- as.character(dbplyr::sql_render(queryConteudo))
  }

  # Hints de DbHints: o bloco externo e removido e os hints passam ao SELECT da carga,
  # o primeiro bloco do comando
  padraoHints <- "^SELECT /\\*\\+ (.*?) \\*/ \\*\nFROM \\(\n([\\s\\S]*)\n\\)$"
  hintsConsulta <- character(0L)
  if(grepl(padraoHints, queryConteudo, perl = TRUE)){
    hintsConsulta <- sub(padraoHints, "\\1", queryConteudo, perl = TRUE)
    queryConteudo <- sub(padraoHints, "\\2", queryConteudo, perl = TRUE)
  }
  # O PARALLEL informado em DbHints substitui o grau nThreadsInsert
  hintParalelo <- if(any(grepl("\\b(NO_)?PARALLEL\\b", hintsConsulta))) character(0L) else
    paste0("PARALLEL(", nThreadsInsert, ")")
  blocoHintsCtas <- paste(c(hintParalelo, hintsConsulta), collapse = " ")

  ## Bind variables
  # Uma declaracao tipada por coluna de bindVariables, a partir do primeiro valor
  # O operador `[[` seguido de `[` preserva a classe do valor (Date, POSIXct, numero, texto)
  # Sem variaveis, a declaracao fica vazia
  bindVariablesDeclare <- stringr::str_c(
    vapply(
      X = names(bindVariables),
      FUN = \(nome) DbDeclareBindVariable(nome, bindVariables[[nome]][1L]),
      FUN.VALUE = character(1L),
      USE.NAMES = FALSE
    ),
    collapse = "\n  "
  )

  # Ocorrencias dos placeholders na ordem do texto
  # Em SQL dinamico, o USING associa por posicao: uma variavel por ocorrencia
  ocorrenciasBind <- character(0L)
  if(ncol(bindVariables) > 0L){
    ocorrenciasBind <- stringr::str_extract_all(
      string = queryConteudo,
      pattern = stringr::str_c(
        "(?<=:)(", stringr::str_c(names(bindVariables), collapse = "|"), ")(?![A-Za-z0-9_])"
      )
    )[[1L]]
  }

  # Clausula USING do EXECUTE IMMEDIATE; vazia quando a query nao tem placeholders
  bindVariablesUsing <- ""
  if(length(ocorrenciasBind) > 0L){
    bindVariablesUsing <- stringr::str_c(
      "USING ", stringr::str_c("\"", ocorrenciasBind, "\"", collapse = ", ")
    )
  }

  # Query da estrutura da tabela, com os literais no lugar dos placeholders
  # O CREATE TABLE nao aceita bind variable (ORA-01027)
  queryDdl <- DbRenderBindVariables(
    queryConteudo = queryConteudo,
    bindVariables = bindVariables
  )

  ## Identificacao do cursor
  # Tag fixa da lineage no comentario PF_LINEAGE do INSERT: pasta base do projeto e
  # nome da tabela. O texto do INSERT nao muda entre execucoes, e a auditoria localiza
  # o cursor em V$SQL pela tag. O Oracle recusa nomes de query block com mais de 20
  # caracteres; por isso o hint QB_NAME leva o nome fixo PF_LINEAGE, que marca o SELECT
  # de toda carga de lineage, e a tag completa fica no comentario
  tagId <- stringr::str_replace_all(
    string = toupper(stringr::str_c(basename(getwd()), "_", nomeTabela)),
    pattern = "[^A-Z0-9_]",
    replacement = "_"
  )

  # Scripts dos nos da auditoria que leem o cursor do INSERT, executados dentro do bloco
  # PL/SQL logo apos a carga, antes que o cursor saia da V$SQL
  scriptsCursor <- purrr::map(
    .x = c(
      cursor_statistics = "oracle_query_cursor_statistics.sql",
      plan_operations = "oracle_query_plan_operations.sql",
      optimizer_environment = "oracle_query_optimizer_environment.sql",
      execution_plan = "oracle_query_execution_plan.sql"
    ),
    .f = \(nodeScript) TemplateRender(
      fileTemplate = nodeScript,
      tagsTemplate = list(tag_id = tagId, tag_table_name = nomeTabela)
    )
  )

  # Parametros do template, registrados tambem no no query da auditoria
  tagsTemplate <- list(
    tag_qb_name = "QB_NAME(PF_LINEAGE)",
    tag_id = tagId,
    tag_table_name = nomeTabela,
    tag_query_content = queryConteudo,
    tag_query_ddl = queryDdl,
    tag_bind_variables = bindVariablesDeclare,
    tag_bind_using = bindVariablesUsing,
    tag_parallel_degree = nThreadsInsert,
    tag_hints = blocoHintsCtas,
    tag_partition_clause = clausulaParticao,
    tag_partition_type = tipoParticao,
    tag_structure_table = stringr::str_sub(stringr::str_c("S_", nomeTabela), 1L, 128L),
    tag_audit_cursor_statistics = scriptsCursor$cursor_statistics,
    tag_audit_plan_operations = scriptsCursor$plan_operations,
    tag_audit_optimizer_environment = scriptsCursor$optimizer_environment,
    tag_audit_execution_plan = scriptsCursor$execution_plan
  )

  # Cria e carrega a tabela pelo template PL/SQL
  DbExecuteTemplate(
    fileTemplate = "oracle_create_table_inmemory_from_query.sql",
    tagsTemplate = tagsTemplate
  )

  # SQL guardado na auditoria: com os valores das bind variables como literais ou com
  # os placeholders, conforme bindVariablesLiteral
  queryAuditoria <- queryConteudo
  if(isTRUE(bindVariablesLiteral)){
    queryAuditoria <- queryDdl
  }

  # Coleta a auditoria da carga
  # O no query registra o SQL, seu resumo SHA-256 e os parametros do template,
  # inclusive as variaveis do bloco PL/SQL
  resultLineage <- DbAudit(
    tagId = tagId,
    nomeTabela = nomeTabela,
    query = list(
      query_text = queryAuditoria,
      query_sha256 = digest::digest(enc2utf8(queryAuditoria), algo = "sha256", serialize = FALSE),
      template_parameters = list(
        table_name = as.character(nomeTabela),
        parallel_degree = as.character(nThreadsInsert),
        hints = blocoHintsCtas,
        partition_clause = as.character(clausulaParticao),
        bind_variables = bindVariablesDeclare
      )
    )
  )

  # Torna a tabela somente leitura depois da auditoria
  # O ALTER TABLE invalida o cursor do INSERT e o retira da V$SQL; por isso vem depois
  # da leitura do cursor. Antes da carga, as particoes de intervalo herdariam o READ
  # ONLY e a propria carga falharia (ORA-14466)
  DBI::dbExecute(
    conn = ConexaoDB(),
    statement = stringr::str_c("ALTER TABLE ", nomeTabela, " READ ONLY")
  )

  # Coleta estatisticas da tabela, quando solicitado
  if(gatherStats){
    DbGatherStats(nomeTabela)
  }

  # Remove da memoria as tabelas temporarias IM_TMP, quando solicitado
  # As tabelas IM_TMP compoem uma tabela final In-Memory (IM) e nao sao
  # removidas quando a propria tabela criada e temporaria
  if(cleanTMP && !stringr::str_detect(nomeTabela, "^IM_TMP")){
    DbCleanTablesMemory(prefixoTabelas = "IM_TMP")
  }

  # Fim do processo
  cli::cli_progress_done(processID)

  # Retorna a auditoria da carga, invisivel
  return(invisible(resultLineage))
}
####
## Fim
#
