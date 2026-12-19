#' @title Criar uma Tabela Oracle In-Memory a partir de uma Query e Auditar o CTAS
#'
#' @usage
#' DbCreateTableMemoryFromQuery(
#'   queryConteudo,
#'   nomeTabela,
#'   bindVariables = tibble(),
#'   gatherStats = FALSE,
#'   nThreadsInsert = 4L,
#'   cleanTMP = FALSE
#' )
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Cria no Oracle Database uma tabela In-Memory (prefixo `IM_`) por
#' `CREATE TABLE AS SELECT` (CTAS), a partir de uma query `dbplyr` ou de um texto
#' SQL, e devolve a auditoria da execução em JSON. Cada chamada corresponde a uma
#' etapa (`step`) do conteúdo da lineage gravado em `ML_FEATURE_LINEAGE`.
#'
#' @details
#' A função executa, em sequência:
#'
#' 1. Normaliza o nome da tabela em maiúsculas e acrescenta o prefixo `IM_`
#'     quando ausente.
#' 1. Monta a declaração das variáveis do bloco PL/SQL com
#'     `DbDeclareBindVariable()`, uma por coluna de `bindVariables`.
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
#'     os hints para o bloco de hints do CTAS; um `PARALLEL` (ou `NO_PARALLEL`) informado
#'     substitui o grau `nThreadsInsert`.
#' 1. Executa o template `ctas_create_table_inmemory_as_select.sql` por
#'     `DbExecuteTemplate()`, com uma tag única de execução no hint `QB_NAME`.
#' 1. Coleta a auditoria por `DbAudit()`, que inclui o nó `query` com o texto
#'     renderizado, o resumo SHA-256 e os parâmetros do template.
#' 1. Opcionalmente, coleta estatísticas e remove as tabelas temporárias
#'     `IM_TMP*`.
#'
#' A tag de execução é `CTAS_` seguida de 8 caracteres de um UUID. Por ser única,
#' localiza em `V$SQL` exatamente o cursor desta execução e cabe no limite de
#' nomes de query block.
#'
#' ::: {.callout-note}
#' **Variáveis do bloco PL/SQL:** os valores de `bindVariables` são concatenados
#' na query por `DbBindVariables()`. O SQL renderizado no R permanece idêntico
#' entre meses, o que torna o resumo `query_sha256` comparável entre gerações da
#' mesma lineage. O comando executado no Oracle contém os literais e, por isso,
#' gera um cursor por execução.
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
#' @param nThreadsInsert Inteiro com o grau de paralelismo do `SELECT` do CTAS
#'   (padrão: `4L`), substituído por um `PARALLEL` vindo de \code{\link{DbHints}}.
#' @param cleanTMP Valor lógico; quando `TRUE` e a tabela não é temporária, remove
#'   da memória as tabelas com prefixo `IM_TMP` (padrão: `FALSE`).
#'
#' @returns Retorna invisivelmente um objeto da classe `json` (`jsonlite`) com a
#'   auditoria do CTAS, no formato de um item de `steps` do contrato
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
#' @importFrom dbplyr sql_render
#' @importFrom digest digest
#' @importFrom glue glue
#' @importFrom stringr str_c str_detect
#' @importFrom uuid UUIDgenerate
#'
#' @export
DbCreateTableMemoryFromQuery <- function(
    queryConteudo,
    nomeTabela,
    bindVariables = tibble(),
    gatherStats = FALSE,
    nThreadsInsert = 4L,
    cleanTMP = FALSE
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

  # Declaracao das variaveis do bloco PL/SQL
  # Cada coluna de bindVariables gera uma linha de declaracao, montada por
  # DbDeclareBindVariable(). O conteudo de cada variavel e o literal SQL do
  # seu valor, que DbBindVariables() concatena na query.
  if(nrow(bindVariables) > 0L){

    # Uma declaracao por variavel, a partir do primeiro valor de cada coluna
    # O operador `[` preserva a classe do valor (Date, POSIXct, numero, texto)
    bindVariablesDeclare <- stringr::str_c(
      mapply(
        FUN = DbDeclareBindVariable,
        nomeVariavel = names(bindVariables),
        valor = lapply(bindVariables, `[`, 1L),
        USE.NAMES = FALSE
      ),
      collapse = "\n"
    )

  } else {
    # Sem variaveis, nenhuma declaracao adicional e incluida no bloco
    bindVariablesDeclare <- ""
  }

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
  if(possui_DATA_REFERENCIA && possui_SEQUENCIA_CLIENTE){
    clausulaParticao <- glue::glue("
      PARTITION BY RANGE (DATA_REFERENCIA) INTERVAL (NUMTOYMINTERVAL(1, 'MONTH'))
      SUBPARTITION BY HASH (SEQUENCIA_CLIENTE) SUBPARTITIONS 16 (
        PARTITION P_{nomeTabela}_DATA_REFERENCIA_LEGACY VALUES LESS THAN (TO_DATE('2000-01-01', 'YYYY-MM-DD'))
      )
    ")

  # Somente DATA_REFERENCIA: range mensal por intervalo
  } else if(possui_DATA_REFERENCIA){
    clausulaParticao <- glue::glue("
      PARTITION BY RANGE (DATA_REFERENCIA) INTERVAL (NUMTOYMINTERVAL(1, 'MONTH')) (
        PARTITION P_INICIAL VALUES LESS THAN (TO_DATE('2000-01-01', 'YYYY-MM-DD'))
      )
    ")

  # Somente SEQUENCIA_CLIENTE: hash, para partition-wise joins
  } else if(possui_SEQUENCIA_CLIENTE){
    clausulaParticao <- "PARTITION BY HASH (SEQUENCIA_CLIENTE) PARTITIONS 16"

  # Sem as colunas de particionamento
  } else {
    clausulaParticao <- character(1L)
  }

  # Renderiza o SQL da query dbplyr sem executar
  if(!is.character(queryConteudo)){
    queryConteudo <- as.character(dbplyr::sql_render(queryConteudo))
  }

  # Hints de DbHints: o bloco externo e removido e os hints passam ao bloco do CTAS,
  # o primeiro bloco do comando, ao lado de QB_NAME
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

  # Tag unica da execucao, inserida no hint QB_NAME do CTAS
  # A tag localiza em V$SQL o cursor desta execucao
  tagId <- stringr::str_c("CTAS_", toupper(substr(uuid::UUIDgenerate(), 1L, 8L)))

  # Parametros do template, registrados tambem no no query da auditoria
  tagsTemplate <- list(
    tag_id = tagId,
    tag_table_name = nomeTabela,
    tag_query_content = queryConteudo,
    tag_bind_variables = bindVariablesDeclare,
    tag_parallel_degree = nThreadsInsert,
    tag_hints = blocoHintsCtas,
    tag_partition_clause = clausulaParticao
  )

  # Executa o CTAS pelo template PL/SQL
  DbExecuteTemplate(
    fileTemplate = "ctas_create_table_inmemory_as_select.sql",
    tagsTemplate = tagsTemplate
  )

  # Coleta a auditoria do CTAS
  # O no query registra o SQL renderizado no R, seu resumo SHA-256 e os
  # parametros do template, inclusive as variaveis do bloco PL/SQL
  resultLineage <- DbAudit(
    tagId = tagId,
    nomeTabela = nomeTabela,
    query = list(
      query_text = queryConteudo,
      query_sha256 = digest::digest(enc2utf8(queryConteudo), algo = "sha256", serialize = FALSE),
      template_parameters = list(
        table_name = as.character(nomeTabela),
        parallel_degree = as.character(nThreadsInsert),
        hints = blocoHintsCtas,
        partition_clause = as.character(clausulaParticao),
        bind_variables = bindVariablesDeclare
      )
    )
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

  # Retorna a auditoria do CTAS, invisivel
  return(invisible(resultLineage))
}
####
## Fim
#
