# Teste do Generate_TARGET de of_inflow e of_outflow e do historico do primeiro
# consentimento de entrada, contra um Oracle local.
# Clientes: 1 consentiu antes da janela (excluido), 2 e 3 na janela (positivos),
# 4 depois da janela e 5 sem consentimento (negativos). Janela: 2026-07-01 a 2026-09-30.
# Variaveis: PF_TEST_REPO, PF_TEST_ORACLE_USER, PF_TEST_ORACLE_PASSWORD, PF_TEST_ORACLE_DSN.

####
## Teste do Generate_TARGET (of_inflow e of_outflow)
#

#### Setup ####
# Pacotes do teste
pacman::p_load(testthat, DBI, ROracle, dplyr, dbplyr, stringr, tibble, purrr, install = FALSE)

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

# Variaveis do bloco PL/SQL: funcoes reais do repositorio
walk(
  .x = c("DbBindVariables.R", "DbDeclareBindVariable.R"),
  .f = \(arquivo){
    sys.source(
      file = file.path(Sys.getenv("PF_TEST_REPO"), "gpc.gerais", "Funcoes", arquivo),
      envir = globalenv()
    )
  }
)

# Gravacao da consulta por bloco PL/SQL, como no template do CTAS
# O SQL renderizado fica em pf_test_sql para conferir a ausencia de datas literais
DbCreateTableMemoryFromQuery <- function(query, nomeTabela, bindVariables = tibble()){
  RemoverTabelaTeste(nomeTabela)
  sqlRenderizado <- as.character(sql_render(query))
  options(pf_test_sql = sqlRenderizado)
  declaracoes <- str_c(
    mapply(
      FUN = DbDeclareBindVariable,
      nomeVariavel = names(bindVariables),
      valor = lapply(bindVariables, `[`, 1L),
      USE.NAMES = FALSE
    ),
    collapse = "\n"
  )
  blocoPlsql <- str_c(
    "DECLARE\n  query_statement CLOB;\n", declaracoes, "\nBEGIN\n",
    "  query_statement := q'[CREATE TABLE ", nomeTabela, " AS SELECT * FROM (\n",
    sqlRenderizado, "\n)]';\n  EXECUTE IMMEDIATE query_statement;\nEND;"
  )
  dbExecute(conn = ConexaoTeste(), statement = blocoPlsql)
  return(invisible(nomeTabela))
}

# Historico gravado pelo proprio teste nos testes do Generate_TARGET
Update_OF_HIST_PRIMEIRO_CONSENT_INFLOW <- function(dataReferencia) invisible(TRUE)
Update_OF_HIST_PRIMEIRO_CONSENT_OUTFLOW <- function(dataReferencia) invisible(TRUE)

# Camada de acesso usada pelo Update_OF_HIST_PRIMEIRO_CONSENT_INFLOW
ConexaoDB <- function() ConexaoTeste()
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
      expect_false(grepl("2026-", getOption("pf_test_sql"), fixed = TRUE))
    })
  }
)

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
    "RECEPT_CONSENTIMENTO_CLI_BTO"
  ),
  .f = RemoverTabelaTeste
)
dbDisconnect(ConexaoTeste())

####
## Fim
#
