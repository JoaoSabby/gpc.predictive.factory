# Teste do Generate_TARGET (of_inflow, of_outflow e desercao), do Filter_PREDICTION, do
# DbPivotWider com binds, da feature store e do historico do primeiro consentimento,
# contra um Oracle local (e um DuckDB em memoria, quando o pacote duckdb existe).
# Clientes: 1 consentiu antes da janela (excluido), 2 e 3 na janela (positivos),
# 4 depois da janela e 5 sem consentimento (negativos). Janela: 2026-07-01 a 2026-09-30.
# Variaveis: PF_TEST_REPO, PF_TEST_ORACLE_USER, PF_TEST_ORACLE_PASSWORD, PF_TEST_ORACLE_DSN.
# Requisitos do usuario de teste: cota no tablespace BDQ_001_DUUD (template real) e
# SELECT ANY DICTIONARY (leitura de V$SQL e V$SQL_BIND_CAPTURE e auditoria da carga).

####
## Teste do Generate_TARGET (of_inflow e of_outflow)
#

#### Setup ####
# Pacotes do teste
pacman::p_load(
  testthat, DBI, ROracle, dplyr, dbplyr, stringr, stringi, tibble, purrr, jsonlite, digest,
  glue, cli,
  install = FALSE
)

# Datas sem deslocamento de fuso entre R e Oracle
Sys.setenv(TZ = "UTC", ORA_SDTZ = "UTC")

# Conexao unica com o Oracle local, reaproveitada pelas chamadas
ConexaoTeste <- function(){
  conexao <- getOption("pf_test_conexao")
  if(!is.null(conexao) && dbIsValid(conexao)){
    return(conexao)
  }
  conexao <- dbConnect(
    drv = Oracle(),
    username = Sys.getenv("PF_TEST_ORACLE_USER"),
    password = Sys.getenv("PF_TEST_ORACLE_PASSWORD"),
    dbname = Sys.getenv("PF_TEST_ORACLE_DSN")
  )
  # Formato de data da sessao OLAP do projeto
  dbExecute(
    conn = conexao,
    statement = "ALTER SESSION SET NLS_DATE_FORMAT = 'YYYY-MM-DD HH24:MI:SS'"
  )
  options(pf_test_conexao = conexao)
  return(conexao)
}

# Leitura de tabela do Oracle local
Db <- function(tabela, ...){
  tabelaLida <- tbl(src = ConexaoTeste(), from = tabela)
  return(tabelaLida)
}

# Conversoes de tipo sem efeito no teste
DbCast <- function(query, ...){
  return(query)
}

# Construtores de conversao sem efeito no teste
DbCastTo_SEQUENCIA_CLIENTE <- function(...) NULL
DbCastToDate <- function(...) NULL
DbCastToInteger <- function(...) NULL
DbCastToLogical <- function(...) NULL

# Criacao e carga da tabela In-Memory: funcoes e templates reais do repositorio
Sys.setenv(R_DIR_TEMPLATE = file.path(Sys.getenv("PF_TEST_REPO"), "gpc.templates"))
walk(
  .x = c(
    "DbBindVariables.R", "DbDeclareBindVariable.R", "DbRenderLiteral.R",
    "DbRenderBindVariables.R", "DbCreateTableMemoryFromQuery.R", "DbExecuteTemplate.R",
    "TemplateRender.R", "TemplateRead.R", "DbAudit.R", "DbAuditNode.R"
  ),
  .f = \(arquivo){
    sys.source(
      file = file.path(Sys.getenv("PF_TEST_REPO"), "gpc.gerais", "Funcoes", arquivo),
      envir = globalenv()
    )
  }
)

# Leitura do cursor do INSERT da carga em V$SQL, pela tag do comentario PF_LINEAGE
# Feita dentro do DbAudit, antes do ALTER TABLE READ ONLY, que retira o cursor da V$SQL
LerCursorCarga <- function(tagId){
  cursorCarga <- dbGetQuery(
    conn = ConexaoTeste(),
    statement = str_c(
      "SELECT sql_id, child_number, loads, executions, sql_fulltext FROM v$sql ",
      "WHERE command_type = 2 AND sql_fulltext LIKE '%PF_LINEAGE: ", tagId, " */%' ",
      "ORDER BY last_active_time DESC FETCH FIRST 1 ROW ONLY"
    )
  )
  # Valores das bind variables capturados pelo Oracle no parse do INSERT
  bindsCapturados <- dbGetQuery(
    conn = ConexaoTeste(),
    statement = str_c(
      "SELECT name, position, datatype_string, value_string FROM v$sql_bind_capture ",
      "WHERE sql_id = '", cursorCarga$SQL_ID[1L], "' AND child_number = ",
      cursorCarga$CHILD_NUMBER[1L], " ORDER BY position"
    )
  )
  # Bind peeking desligado no cursor (_optim_peek_user_binds = false)
  peekDesligado <- dbGetQuery(
    conn = ConexaoTeste(),
    statement = str_c(
      "SELECT COUNT(*) AS N FROM v$sql_optimizer_env WHERE sql_id = '",
      cursorCarga$SQL_ID[1L], "' AND child_number = ", cursorCarga$CHILD_NUMBER[1L],
      " AND name = '_optim_peek_user_binds' AND LOWER(value) = 'false'"
    )
  )$N
  leitura <- list(cursor = cursorCarga, binds = bindsCapturados, peek = peekDesligado)
  return(leitura)
}

# Auditoria real, com a leitura do cursor guardada para as conferencias do teste
DbAuditRepositorio <- DbAudit
DbAudit <- function(tagId, nomeTabela, query = NULL){
  options(pf_test_leitura = LerCursorCarga(tagId))
  auditoria <- DbAuditRepositorio(tagId = tagId, nomeTabela = nomeTabela, query = query)
  options(pf_test_auditoria = auditoria)
  return(auditoria)
}


# Historico gravado pelo proprio teste nos testes do Generate_TARGET
Update_OF_HIST_PRIMEIRO_CONSENT_INFLOW <- function(dataReferencia) invisible(TRUE)
Update_OF_HIST_PRIMEIRO_CONSENT_OUTFLOW <- function(dataReferencia) invisible(TRUE)

# Camada de acesso usada pelo Update_OF_HIST_PRIMEIRO_CONSENT_INFLOW e pelo Filter_PREDICTION
ConexaoDB <- function() ConexaoTeste()

# DuckDB em memoria do teste da feature store
DuckdbConnection <- function() getOption("pf_test_duckdb")
DbExists <- function(query) nrow(collect(head(query, 1L))) > 0L
DbCreateTableFromQuery <- function(query, nomeTabela){
  RemoverTabelaTeste(nomeTabela)
  compute(query, name = nomeTabela, temporary = FALSE)
  return(invisible(nomeTabela))
}

# Remocao de tabela do teste, quando existe
RemoverTabelaTeste <- function(nomeTabela){
  if(dbExistsTable(conn = ConexaoTeste(), name = nomeTabela)){
    dbRemoveTable(conn = ConexaoTeste(), name = nomeTabela)
  }
  return(invisible(TRUE))
}

#### Dados ####
# Clientes validos de treino
RemoverTabelaTeste("IM_ML_CLIENTES_VALIDOS_TREINO")
dbWriteTable(
  conn = ConexaoTeste(),
  name = "IM_ML_CLIENTES_VALIDOS_TREINO",
  value = tibble(SEQUENCIA_CLIENTE = 1:5)
)

# Primeiro consentimento de cada cliente com evento
primeiroConsentimento <- as.POSIXct(
  c("2026-03-01", "2026-07-01", "2026-09-01", "2026-10-01"),
  tz = "UTC"
)

# Historicos de inflow e outflow com as mesmas datas
walk(
  .x = c("INFLOW", "OUTFLOW"),
  .f = \(evento){
    nomeTabela <- str_c("OF_HIST_PRIMEIRO_CONSENT_", evento)
    historico <- tibble(SEQUENCIA_CLIENTE = 1:4, DATA = primeiroConsentimento)
    names(historico)[2L] <- str_c("PRIMEIRO_CONSENT_", evento)
    RemoverTabelaTeste(nomeTabela)
    dbWriteTable(conn = ConexaoTeste(), name = nomeTabela, value = historico)
  }
)

#### Testes ####
# Target esperado para os cinco clientes
targetEsperado <- tibble(
  SEQUENCIA_CLIENTE = 2:5,
  TARGET = c(1L, 1L, 0L, 0L),
  EVENT_DATE = as.Date(c("2026-07-01", "2026-09-01", "2026-09-01", "2026-09-01"))
)

# Executa e confere o target de cada learning task
walk(
  .x = c("of_inflow", "of_outflow"),
  .f = \(learningTask){
    test_that(str_c("Generate_TARGET de ", learningTask), {
      sys.source(
        file = file.path(
          Sys.getenv("PF_TEST_REPO"),
          str_c("gpc.predictive.", learningTask),
          "Funcoes", "Generate_TARGET.R"
        ),
        envir = globalenv()
      )
      # A tag PF_LINEAGE usa a pasta base do projeto, como no pipeline
      setwd(file.path(Sys.getenv("PF_TEST_REPO"), str_c("gpc.predictive.", learningTask)))
      nomeTabela <- Generate_TARGET(
        tabelaClientesValidosTreino = "IM_ML_CLIENTES_VALIDOS_TREINO",
        targetModel = str_c(str_to_upper(learningTask), "_TESTE"),
        dataReferencia = "2026-09-01",
        dataTargetStart = "2026-07-01",
        dataTargetLimit = "2026-09-30",
        predictionHorizon = 3L
      )
      targetObtido <- Db(nomeTabela) |>
        select(SEQUENCIA_CLIENTE, TARGET, EVENT_DATE) |>
        collect() |>
        mutate(
          SEQUENCIA_CLIENTE = as.integer(SEQUENCIA_CLIENTE),
          TARGET = as.integer(TARGET),
          EVENT_DATE = as.Date(EVENT_DATE)
        ) |>
        arrange(SEQUENCIA_CLIENTE)
      expect_equal(targetObtido, targetEsperado)

      # SQL executado no Oracle: placeholders e nenhuma data no texto do INSERT
      tagId <- str_c("GPC_PREDICTIVE_", str_to_upper(learningTask), "_", nomeTabela)
      leitura <- getOption("pf_test_leitura")
      cursorCarga <- leitura$cursor
      cat("\n==== SQL executado (", tagId, ") sql_id = ", cursorCarga$SQL_ID, " ====\n",
          cursorCarga$SQL_FULLTEXT, "\n", sep = "")
      expect_equal(nrow(cursorCarga), 1L)
      expect_true(grepl(":dataTargetStart", cursorCarga$SQL_FULLTEXT, fixed = TRUE))
      expect_true(grepl(":dataTargetLimit", cursorCarga$SQL_FULLTEXT, fixed = TRUE))
      expect_true(grepl(":dataReferencia", cursorCarga$SQL_FULLTEXT, fixed = TRUE))
      expect_false(grepl("2026-", cursorCarga$SQL_FULLTEXT, fixed = TRUE))
      expect_true(grepl("QB_NAME(PF_LINEAGE)", cursorCarga$SQL_FULLTEXT, fixed = TRUE))

      # Binds capturados e bind peeking ligado
      print(leitura$binds)
      expect_setequal(
        str_to_upper(unique(leitura$binds$NAME)),
        c(":DATAREFERENCIA", ":DATATARGETSTART", ":DATATARGETLIMIT")
      )
      expect_equal(as.integer(leitura$peek), 0L)

      # Auditoria da carga: mesmo cursor, plano lido e tabela somente leitura
      auditoria <- jsonlite::fromJSON(getOption("pf_test_auditoria"))
      expect_equal(auditoria$sql_id, cursorCarga$SQL_ID)
      expect_equal(auditoria$tag_id, tagId)
      expect_false(grepl("ORA-", paste(unlist(auditoria$execution_plan), collapse = " ")))
      somenteLeitura <- dbGetQuery(
        conn = ConexaoTeste(),
        statement = str_c("SELECT read_only FROM user_tables WHERE table_name = '", nomeTabela, "'")
      )$READ_ONLY
      expect_equal(somenteLeitura, "YES")
    })
  }
)

# Predicao sem quem ja consentiu ate o fim do mes de referencia (historico dos dados acima)
test_that("Filter_PREDICTION de of_inflow e of_outflow", {
  walk(
    .x = c("of_inflow", "of_outflow"),
    .f = \(learningTask){
      sys.source(
        file = file.path(
          Sys.getenv("PF_TEST_REPO"),
          str_c("gpc.predictive.", learningTask),
          "Funcoes", "Filter_PREDICTION.R"
        ),
        envir = globalenv()
      )
      predicoesFiltradas <- Filter_PREDICTION(
        predictionScores = tibble(SEQUENCIA_CLIENTE = 1:5, TARGET_PROB = 0.5),
        table_TARGET = "IM_ML_TARGET_TESTE",
        dataTargetLimit = "2026-09-30"
      )
      # Clientes 1, 2 e 3 consentiram ate 2026-09-30; 4 consentiu depois e 5 nunca
      expect_equal(predicoesFiltradas$SEQUENCIA_CLIENTE, 4:5)
    }
  )
})

# Target da desercao: primeiro mes inativo na janela do target
test_that("Generate_TARGET de desercao", {
  RemoverTabelaTeste("POS_KPI_CLIENTE_PF_MES")
  dbWriteTable(
    conn = ConexaoTeste(),
    name = "POS_KPI_CLIENTE_PF_MES",
    value = tibble(
      SEQUENCIA_CLIENTE = c(1L, 2L, 2L, 3L, 4L),
      DATA_REFERENCIA = as.POSIXct(
        c("2026-10-01", "2026-08-01", "2026-09-01", "2026-06-01", "2026-08-01"),
        tz = "UTC"
      ),
      IND_ATIVO = c("N", "N", "N", "N", "S")
    )
  )
  sys.source(
    file = file.path(
      Sys.getenv("PF_TEST_REPO"), "gpc.predictive.desercao", "Funcoes", "Generate_TARGET.R"
    ),
    envir = globalenv()
  )
  setwd(file.path(Sys.getenv("PF_TEST_REPO"), "gpc.predictive.desercao"))
  nomeTabela <- Generate_TARGET(
    tabelaClientesValidosTreino = "IM_ML_CLIENTES_VALIDOS_TREINO",
    targetModel = "DESERCAO_TESTE",
    dataReferencia = "2026-09-01",
    dataTargetStart = "2026-07-01",
    dataTargetLimit = "2026-09-30",
    predictionHorizon = 3L
  )
  targetObtido <- Db(nomeTabela) |>
    select(SEQUENCIA_CLIENTE, TARGET, EVENT_DATE) |>
    collect() |>
    mutate(
      SEQUENCIA_CLIENTE = as.integer(SEQUENCIA_CLIENTE),
      TARGET = as.integer(TARGET),
      EVENT_DATE = as.Date(EVENT_DATE)
    ) |>
    arrange(SEQUENCIA_CLIENTE)
  # Cliente 2 ficou inativo em 2026-08 (positivo); 1 depois da janela, 3 antes e 4 ativo
  expect_equal(
    targetObtido,
    tibble(
      SEQUENCIA_CLIENTE = 1:5,
      TARGET = c(0L, 1L, 0L, 0L, 0L),
      EVENT_DATE = as.Date(c("2026-09-01", "2026-08-01", "2026-09-01", "2026-09-01", "2026-09-01"))
    )
  )
  cursorCarga <- getOption("pf_test_leitura")$cursor
  expect_true(grepl(":dataTargetStart", cursorCarga$SQL_FULLTEXT, fixed = TRUE))
  expect_false(grepl("2026-", cursorCarga$SQL_FULLTEXT, fixed = TRUE))
})

# DbPivotWider dentro da carga: as categorias sao lidas com os literais, e o INSERT, com binds
test_that("DbPivotWider com bind variables", {
  sys.source(
    file = file.path(Sys.getenv("PF_TEST_REPO"), "gpc.gerais", "Funcoes", "DbPivotWider.R"),
    envir = globalenv()
  )
  RemoverTabelaTeste("PF_TESTE_PIVOT_ORIGEM")
  dbWriteTable(
    conn = ConexaoTeste(),
    name = "PF_TESTE_PIVOT_ORIGEM",
    value = tibble(
      SEQUENCIA_CLIENTE = c(1L, 1L, 2L, 3L),
      DATA_REFERENCIA = as.POSIXct(
        c("2026-08-01", "2026-08-01", "2026-08-01", "2026-07-01"),
        tz = "UTC"
      ),
      CATEGORIA = c("A", "B", "A", "C"),
      QTD = c(10, 20, 30, 40)
    )
  )
  # A categoria C so existe em outro mes e nao pode virar coluna
  GerarPivotTeste <- function(){
    bindVariables <- tibble(dataFeatures = as.Date("2026-08-01"))
    Db("PF_TESTE_PIVOT_ORIGEM") |>
      filter(DATA_REFERENCIA == !!DbBindVariables("dataFeatures")) |>
      select(SEQUENCIA_CLIENTE, CATEGORIA, QTD) |>
      DbPivotWider(names_from = CATEGORIA, values_from = QTD, values_fill = 0) |>
      DbCreateTableMemoryFromQuery(
        nomeTabela = "IM_PF_TESTE_PIVOT",
        bindVariables = bindVariables
      )
    return(invisible(TRUE))
  }
  setwd(file.path(Sys.getenv("PF_TEST_REPO"), "gpc.predictive.factory"))
  GerarPivotTeste()
  pivotObtido <- Db("IM_PF_TESTE_PIVOT") |>
    collect() |>
    mutate(SEQUENCIA_CLIENTE = as.integer(SEQUENCIA_CLIENTE)) |>
    arrange(SEQUENCIA_CLIENTE)
  expect_equal(sort(colnames(pivotObtido)), c("A", "B", "SEQUENCIA_CLIENTE"))
  expect_equal(pivotObtido$A, c(10, 30))
  expect_equal(pivotObtido$B, c(20, 0))
  cursorCarga <- getOption("pf_test_leitura")$cursor
  expect_true(grepl(":dataFeatures", cursorCarga$SQL_FULLTEXT, fixed = TRUE))
  expect_false(grepl("2026-", cursorCarga$SQL_FULLTEXT, fixed = TRUE))
})

# Feature store: cliente repetido interrompe a carga em im, antes do treino
test_that("Publish_ML_FEATURE_STORE recusa SEQUENCIA_CLIENTE repetida", {
  skip_if_not_installed("duckdb")
  conexaoDuckdb <- dbConnect(duckdb::duckdb())
  on.exit(dbDisconnect(conexaoDuckdb, shutdown = TRUE), add = TRUE)
  dbExecute(conexaoDuckdb, "ATTACH ':memory:' AS im")
  dbExecute(conexaoDuckdb, "ATTACH ':memory:' AS ora_bulk")
  dbExecute(conexaoDuckdb, str_c(
    "CREATE TABLE im.ML_FEATURE_STORE (ID_ML_FEATURE_GENERATION INTEGER, ",
    "DATA_REFERENCIA DATE, SEQUENCIA_CLIENTE INTEGER, VALOR DOUBLE)"
  ))
  dbExecute(conexaoDuckdb, str_c(
    "CREATE TABLE ora_bulk.IM_PF_FS_UNICO AS SELECT * FROM (VALUES ",
    "(1, DATE '2026-08-15', 1.0), (2, DATE '2026-08-15', 2.0)) ",
    "t(SEQUENCIA_CLIENTE, DATA_REFERENCIA_FEATURE, VALOR)"
  ))
  dbExecute(conexaoDuckdb, str_c(
    "CREATE TABLE ora_bulk.IM_PF_FS_REPETIDO AS SELECT * FROM (VALUES ",
    "(1, DATE '2026-08-15', 1.0), (1, DATE '2026-08-15', 3.0)) ",
    "t(SEQUENCIA_CLIENTE, DATA_REFERENCIA_FEATURE, VALOR)"
  ))
  options(pf_test_duckdb = conexaoDuckdb)
  walk(
    .x = c(
      file.path("gpc.gerais", "Funcoes", "DuckdbBindParams.R"),
      file.path("gpc.predictive.factory", "Funcoes", "Publish_ML_FEATURE_STORE.R")
    ),
    .f = \(arquivo){
      sys.source(file = file.path(Sys.getenv("PF_TEST_REPO"), arquivo), envir = globalenv())
    }
  )
  # Um cliente por linha: grava as duas linhas
  expect_equal(
    Publish_ML_FEATURE_STORE(
      table_FEATURE_STORE = "IM_PF_FS_UNICO",
      featureGeneration = -202608L,
      featureGenerationProcessed = FALSE
    ),
    2
  )
  # Cliente repetido: interrompe com a contagem de repetidos
  expect_error(
    Publish_ML_FEATURE_STORE(
      table_FEATURE_STORE = "IM_PF_FS_REPETIDO",
      featureGeneration = -202609L,
      featureGenerationProcessed = FALSE
    ),
    "1 linha\\(s\\) repetida"
  )
})

# Literais, declaracoes tipadas e troca dos placeholders
test_that("DbDeclareBindVariable e DbRenderBindVariables", {
  expect_equal(
    DbDeclareBindVariable("dataFeatures", as.Date("2026-08-01")),
    "\"dataFeatures\" DATE := DATE '2026-08-01';"
  )
  expect_equal(DbDeclareBindVariable("janela", 36L), "\"janela\" NUMBER := 36;")
  expect_equal(
    DbDeclareBindVariable("evento", "O'BRIEN"),
    "\"evento\" VARCHAR2(4000) := 'O''BRIEN';"
  )
  expect_equal(
    DbDeclareBindVariable("instante", as.POSIXct("2026-08-01 13:45:00", tz = "UTC")),
    "\"instante\" DATE := TO_DATE('2026-08-01 13:45:00', 'YYYY-MM-DD HH24:MI:SS');"
  )
  expect_error(DbDeclareBindVariable("data-feature", 1), "identificador")
  expect_equal(
    DbRenderBindVariables(
      queryConteudo = "WHERE A = :dataFeature AND B = :dataFeatureEnd",
      bindVariables = tibble(dataFeature = as.Date("2026-08-01"), dataFeatureEnd = 3L)
    ),
    "WHERE A = DATE '2026-08-01' AND B = 3"
  )
})

# Historico do primeiro consentimento: tabela inexistente e mes nao carregado
test_that("Update_OF_HIST_PRIMEIRO_CONSENT_INFLOW", {
  RemoverTabelaTeste("RECEPT_CONSENTIMENTO_CLI_BTO")
  dbWriteTable(
    conn = ConexaoTeste(),
    name = "RECEPT_CONSENTIMENTO_CLI_BTO",
    value = tibble(
      SEQUENCIA_CLIENTE = c(1L, 1L, 2L, 3L),
      DATA_REFERENCIA = as.POSIXct(
        c("2026-03-01", "2026-05-01", "2026-07-01", "2026-09-01"),
        tz = "UTC"
      ),
      COD_SITUACAO_CONSENTIMENTO = c(1L, 1L, 1L, 2L)
    )
  )
  RemoverTabelaTeste("OF_HIST_PRIMEIRO_CONSENT_INFLOW")
  sys.source(
    file = file.path(
      Sys.getenv("PF_TEST_REPO"),
      "gpc.predictive.of_inflow", "Funcoes", "Update_OF_HIST_PRIMEIRO_CONSENT_INFLOW.R"
    ),
    envir = globalenv()
  )
  # Primeira execucao: a tabela nao existe e e criada
  expect_true(Update_OF_HIST_PRIMEIRO_CONSENT_INFLOW("2026-07-01"))
  historico <- Db("OF_HIST_PRIMEIRO_CONSENT_INFLOW") |>
    collect() |>
    mutate(
      SEQUENCIA_CLIENTE = as.integer(SEQUENCIA_CLIENTE),
      PRIMEIRO_CONSENT_INFLOW = as.Date(PRIMEIRO_CONSENT_INFLOW)
    ) |>
    arrange(SEQUENCIA_CLIENTE)
  expect_equal(
    historico,
    tibble(
      SEQUENCIA_CLIENTE = 1:2,
      PRIMEIRO_CONSENT_INFLOW = as.Date(c("2026-03-01", "2026-07-01"))
    )
  )
  # Mes sem consentimento autorizado na origem: interrompe
  expect_error(
    Update_OF_HIST_PRIMEIRO_CONSENT_INFLOW("2026-08-01"),
    "ainda não carregado"
  )
})

#### Limpeza ####
# Remove as tabelas do teste e fecha a conexao
walk(
  .x = c(
    "IM_ML_CLIENTES_VALIDOS_TREINO",
    "OF_HIST_PRIMEIRO_CONSENT_INFLOW", "OF_HIST_PRIMEIRO_CONSENT_OUTFLOW",
    "IM_ML_TARGET_OF_INFLOW_TESTE", "IM_ML_TARGET_OF_OUTFLOW_TESTE",
    "RECEPT_CONSENTIMENTO_CLI_BTO", "POS_KPI_CLIENTE_PF_MES", "IM_ML_TARGET_DESERCAO_TESTE",
    "PF_TESTE_PIVOT_ORIGEM", "IM_PF_TESTE_PIVOT"
  ),
  .f = RemoverTabelaTeste
)
dbDisconnect(ConexaoTeste())

####
## Fim
#
