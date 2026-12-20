# Teste das macros VW_ML_*, das funcoes DbQuery_* e DbExtract_*, do Filter_PREDICTION no
# ultimo dia do mes e da primeira carga concorrente com a auditoria, em um Oracle local.
# O fuso e America/Sao_Paulo e ORA_SDTZ fica ausente de proposito: as datas ligadas como
# texto com TO_DATE nao dependem do fuso da sessao.
# Uso: Rscript tests/test-DbQuery.R (as funcoes ficam no ambiente global, sem test_file).
# Variaveis: PF_TEST_REPO, PF_TEST_ORACLE_USER, PF_TEST_ORACLE_PASSWORD, PF_TEST_ORACLE_DSN.
# Requisitos do usuario de teste: cota no tablespace BDQ_001_DUUD, SELECT ANY DICTIONARY,
# CREATE TABLE e CREATE PROCEDURE.
# Atencao: o teste apaga e recria as tabelas ML_* do usuario; por isso so aceita usuario
# com nome iniciado por PF_TEST.

####
## Teste das consultas de conferencia no Oracle
#

#### Setup ####
# Pacotes do teste
pacman::p_load(
  testthat, DBI, ROracle, dplyr, dbplyr, stringr, stringi, tibble, purrr, jsonlite, digest,
  glue, cli, rlang, collapse,
  install = FALSE
)

# Fuso do projeto, sem o fuso da sessao Oracle
Sys.setenv(TZ = "America/Sao_Paulo")
Sys.unsetenv("ORA_SDTZ")

# Recusa usuario que nao seja de teste, pois as tabelas ML_* sao apagadas
if(!startsWith(Sys.getenv("PF_TEST_ORACLE_USER"), "PF_TEST")){
  stop("O teste só roda com um usuário Oracle iniciado por PF_TEST.")
}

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
  options(pf_test_conexao = conexao)
  return(conexao)
}

# Conexao usada pelas funcoes do repositorio
ConexaoDB <- function() ConexaoTeste()

# Leitura de tabela do Oracle local
Db <- function(tabela, ...){
  tabelaLida <- tbl(src = ConexaoTeste(), from = tabela)
  return(tabelaLida)
}

# Conversoes de tipo sem efeito no teste
DbCast <- function(query, ...) query
DbCastTo_SEQUENCIA_CLIENTE <- function(...) NULL
DbCastToDate <- function(...) NULL
DbCastToInteger <- function(...) NULL
DbCastToLogical <- function(...) NULL

# Carrega as funcoes e aponta para os templates reais do repositorio
CarregarRepositorio <- function(){
  Sys.setenv(R_DIR_TEMPLATE = file.path(Sys.getenv("PF_TEST_REPO"), "gpc.templates"))
  arquivos <- c(
    "DbBindVariables.R", "DbDeclareBindVariable.R", "DbRenderLiteral.R",
    "DbRenderBindVariables.R", "DbCreateTableMemoryFromQuery.R", "DbExecuteTemplate.R",
    "TemplateRender.R", "TemplateRead.R", "DbAudit.R", "DbAuditNode.R",
    "DbQuery_ML_FEATURE.R", "DbQuery_ML_MODEL.R", "DbQuery_ML_MODEL_PREDICTION.R",
    "DbQuery_VW_ML_FEATURE_LINEAGE.R", "DbQuery_VW_ML_MODEL_ARTIFACT.R",
    "DbExtract_ML_MODEL_ARTIFACT.R"
  )
  walk(
    .x = file.path(Sys.getenv("PF_TEST_REPO"), "gpc.gerais", "Funcoes", arquivos),
    .f = \(arquivo) sys.source(file = arquivo, envir = globalenv())
  )
  return(invisible(TRUE))
}
CarregarRepositorio()

# Executa um comando e confirma a transacao
ExecutarTeste <- function(comando, valores = NULL){
  if(is.null(valores)){
    dbExecute(conn = ConexaoTeste(), statement = comando)
  } else {
    dbExecute(conn = ConexaoTeste(), statement = comando, data = valores)
  }
  dbCommit(conn = ConexaoTeste())
  return(invisible(TRUE))
}

# Tabelas do projeto e do teste
tabelasProjeto <- c(
  "ML_LIBRARY_ARTIFACT", "ML_FEATURE_GENERATION", "ML_FEATURE_LINEAGE", "ML_FEATURE_STORE",
  "ML_MODEL_REGISTRY", "ML_MODEL_ARTIFACT", "ML_MODEL_TARGET", "ML_MODEL_PREDICTION"
)
tabelasTeste <- c(
  tabelasProjeto, "OF_HIST_PRIMEIRO_CONSENT_INFLOW", "OF_HIST_PRIMEIRO_CONSENT_OUTFLOW",
  "PF_TESTE_CORRIDA_ORIGEM", paste0("IM_PF_TESTE_CORRIDA_", 1:6), "PF_AUDIT_SNAPSHOT"
)

# Remove as tabelas do teste e as macros VW_ML_*, quando existem
RemoverObjetosTeste <- function(){
  objetos <- dbGetQuery(
    conn = ConexaoTeste(),
    statement = paste(
      "SELECT OBJECT_TYPE, OBJECT_NAME FROM USER_OBJECTS",
      "WHERE OBJECT_TYPE = 'TABLE' OR",
      "(OBJECT_TYPE = 'FUNCTION' AND OBJECT_NAME LIKE 'VW\\_ML\\_%' ESCAPE '\\')"
    )
  ) |>
    filter(OBJECT_TYPE == "FUNCTION" | OBJECT_NAME %in% tabelasTeste) |>
    mutate(OPCAO = if_else(OBJECT_TYPE == "TABLE", "PURGE", ""))
  walk(
    .x = glue_data(objetos, "DROP {OBJECT_TYPE} {OBJECT_NAME} {OPCAO}"),
    .f = ExecutarTeste
  )
  return(invisible(TRUE))
}

# Converte bytes em hexadecimal, forma em que o conteudo vai como bind variable
ConverterHex <- function(conteudo){
  conteudoHex <- paste(as.character(conteudo), collapse = "")
  return(conteudoHex)
}

# Cadastra um artefato e grava o conteudo na coluna do seu armazenamento
InserirArtefato <- function(idArtefato, objeto, armazenamento, conteudo){
  ExecutarTeste(
    comando = paste(
      "INSERT INTO ML_LIBRARY_ARTIFACT VALUES",
      "(:1, :2, 'AUDIT', 'JSON', 'DOCUMENT', :3, TO_BLOB(HEXTORAW('7B7D')))"
    ),
    valores = tibble(id = idArtefato, objeto = objeto, armazenamento = armazenamento)
  )
  ExecutarTeste(
    comando = glue(
      "INSERT INTO ML_MODEL_ARTIFACT (ID_ML_MODEL_REGISTRY, ID_ML_LIBRARY_ARTIFACT, ",
      "CONTENT_HASH256, CONTENT_METADATA, CONTENT_{armazenamento}) ",
      "VALUES (7, :1, :2, TO_BLOB(HEXTORAW('7B7D')), TO_BLOB(HEXTORAW(:3)))"
    ),
    valores = tibble(
      id = idArtefato,
      hash = digest(object = conteudo, algo = "sha256", serialize = FALSE),
      conteudo = ConverterHex(conteudo)
    )
  )
  return(invisible(TRUE))
}

#### Carga concorrente ####
# Vem antes das tabelas ML_*, que ocupariam o tablespace do teste, e parte de um usuario sem
# objetos do teste
RemoverObjetosTeste()

# Carga de uma tabela em um processo da corrida; devolve os nos do cursor preenchidos
CarregarTabelaCorrida <- function(numeroProcesso){
  setwd(file.path(Sys.getenv("PF_TEST_REPO"), "gpc.predictive.factory"))
  DbCreateTableMemoryFromQuery(
    queryConteudo = filter(
      Db("PF_TESTE_CORRIDA_ORIGEM"),
      DATA_TESTE == !!DbBindVariables("dataReferencia")
    ),
    nomeTabela = str_c("IM_PF_TESTE_CORRIDA_", numeroProcesso),
    bindVariables = tibble(dataReferencia = as.Date("2026-03-01"))
  )
  nosPreenchidos <- dbGetQuery(
    conn = ConexaoTeste(),
    statement = paste(
      "SELECT NODE_NAME FROM PF_AUDIT_SNAPSHOT",
      "WHERE DBMS_LOB.GETLENGTH(NODE_CONTENT) > 0 ORDER BY NODE_NAME"
    )
  )$NODE_NAME
  return(nosPreenchidos)
}

# Seis processos fazem a primeira carga ao mesmo tempo, sem a PF_AUDIT_SNAPSHOT
# A origem nao tem DATA_REFERENCIA, para a tabela ter menos particoes e caber no tablespace
test_that("Primeira carga concorrente cria a PF_AUDIT_SNAPSHOT uma vez", {
  ExecutarTeste(paste(
    "CREATE TABLE PF_TESTE_CORRIDA_ORIGEM AS",
    "SELECT LEVEL AS SEQUENCIA_CLIENTE, DATE '2026-03-01' AS DATA_TESTE",
    "FROM DUAL CONNECT BY LEVEL <= 1000"
  ))
  expect_false(dbExistsTable(conn = ConexaoTeste(), name = "PF_AUDIT_SNAPSHOT"))

  # Processos com a conexao aberta antes da carga, para comecarem juntos
  processos <- parallel::makePSOCKcluster(6L)
  on.exit(parallel::stopCluster(processos), add = TRUE)
  parallel::clusterExport(
    cl = processos,
    varlist = c(
      "ConexaoTeste", "ConexaoDB", "Db", "DbCast", "DbCastTo_SEQUENCIA_CLIENTE",
      "DbCastToDate", "DbCastToInteger", "DbCastToLogical", "CarregarRepositorio"
    )
  )
  parallel::clusterEvalQ(cl = processos, expr = {
    pacman::p_load(
      DBI, ROracle, dplyr, dbplyr, stringr, stringi, tibble, purrr, jsonlite, digest, glue,
      cli, rlang, collapse,
      install = FALSE
    )
    CarregarRepositorio()
    dbIsValid(ConexaoTeste())
  })

  # Todos terminam sem erro, com os quatro nos do cursor
  nosProcessos <- parallel::clusterApply(
    cl = processos,
    x = 1:6,
    fun = CarregarTabelaCorrida
  )
  nosCursor <- c(
    "cursor_statistics", "execution_plan", "optimizer_environment", "plan_operations"
  )
  expect_equal(nosProcessos, rep(list(nosCursor), times = 6L))

  # Fecha as sessoes, que prendem a tabela temporaria
  parallel::clusterEvalQ(cl = processos, expr = dbDisconnect(ConexaoTeste()))
})

#### Dados ####
# Sem as tabelas da corrida; cria as tabelas reais, com os indices no tablespace de dados
RemoverObjetosTeste()
scriptTabelas <- readLines(
  con = file.path(
    Sys.getenv("PF_TEST_REPO"), "gpc.predictive.factory", "Sources",
    "oracle_predictive_factory_create_tables_ML.sql"
  ),
  encoding = "UTF-8"
) |>
  paste(collapse = "\n") |>
  str_remove_all("(?m)^\\s*--.*$") |>
  str_replace_all("BDQ_001_IUUB", "BDQ_001_DUUD")
walk(
  .x = tabelasProjeto,
  .f = \(nomeTabela){
    comandoTabela <- scriptTabelas |>
      str_extract(str_c("(?ms)^CREATE TABLE ", nomeTabela, " \\(.*?;[ ]*$")) |>
      str_remove(";\\s*$")
    ExecutarTeste(comandoTabela)
  }
)

# Geracao 1 (treino) e 2 (predicao), modelo 7 e os registros do cliente
walk(
  .x = c(
    paste(
      "INSERT INTO ML_FEATURE_GENERATION",
      "(ID_ML_FEATURE_GENERATION, DATA_REFERENCIA, LANDMARK_WINDOW, SUMMARY_WINDOW)",
      "SELECT 1, DATE '2026-03-01', 12, 1 FROM DUAL UNION ALL",
      "SELECT 2, DATE '2026-06-01', 12, 1 FROM DUAL"
    ),
    paste(
      "INSERT INTO ML_MODEL_REGISTRY (ID_ML_MODEL_REGISTRY, DATA_REFERENCIA,",
      "ID_ML_FEATURE_GENERATION, PREDICTION_HORIZON, TARGET_MODEL, ORCHESTRATOR,",
      "RUNTIME_LANGUAGE) VALUES (7, DATE '2026-03-01', 1, 3, 'OF_INFLOW', 'targets', 'R')"
    ),
    paste(
      "INSERT INTO ML_MODEL_TARGET (ID_ML_MODEL_REGISTRY, ID_ML_FEATURE_GENERATION,",
      "DATA_REFERENCIA, SEQUENCIA_CLIENTE, EVENT_DATE, RESAMPLE_SPLIT)",
      "VALUES (7, 1, DATE '2026-03-01', 1, DATE '2026-04-01', 'TRAIN')"
    ),
    paste(
      "INSERT INTO ML_FEATURE_STORE (ID_ML_FEATURE_GENERATION, DATA_REFERENCIA,",
      "SEQUENCIA_CLIENTE, \"EstadoCivil\", \"Idade\", \"Montante_SFN\")",
      "SELECT 1, DATE '2026-03-01', 1, 2, 40, 10.5 FROM DUAL UNION ALL",
      "SELECT 2, DATE '2026-06-01', 1, 2, 41, 20.5 FROM DUAL UNION ALL",
      "SELECT 2, DATE '2026-06-01', 2, 1, 52, 30.5 FROM DUAL"
    )
  ),
  .f = ExecutarTeste
)

# Predicoes de tres clientes, uma por faixa de risco; o cliente 3 nao esta na store
predicoesEsperadas <- tibble(
  SEQUENCIA_CLIENTE = 1:3,
  TARGET_LEVEL = 1:3,
  TARGET_INDICATOR_RYG = c("Verde", "Amarelo", "Vermelho"),
  TARGET_MEDIAN_SIM = 0.71
)
ExecutarTeste(
  comando = paste(
    "INSERT INTO ML_MODEL_PREDICTION",
    "VALUES (7, 2, DATE '2026-06-01', :1, 0.5, 'Sim', :2)"
  ),
  valores = tibble(
    cliente = predicoesEsperadas$SEQUENCIA_CLIENTE,
    detalhes = as.character(glue_data(
      predicoesEsperadas,
      '{{"TARGET_LEVEL":{TARGET_LEVEL},"TARGET_INDICATOR_RYG":"{TARGET_INDICATOR_RYG}",',
      '"TARGET_MEDIAN_SIM":{TARGET_MEDIAN_SIM}}}'
    ))
  )
)

# Lineage com uma etapa, que documenta a coluna Idade
ExecutarTeste(
  comando = paste(
    "INSERT INTO ML_FEATURE_LINEAGE VALUES (1, 'GENERATE_FEATURE_TESTE',",
    "DATE '2026-03-01', TO_BLOB(HEXTORAW(:1)), TO_BLOB(HEXTORAW(:2)))"
  ),
  valores = tibble(
    contrato = ConverterHex(charToRaw('{"eventType":"COMPLETE","job":{"name":"teste"}}')),
    conteudo = ConverterHex(charToRaw(str_c(
      '{"steps":[{"tag_id":"TAG_TESTE","sql_id":"abc",',
      '"query":{"query_text":"SELECT 1","template_parameters":{"table_name":"IM_TESTE"}},',
      '"table_columns":[{"COLUMN_ID":1,"COLUMN_NAME":"Idade","DATA_TYPE":"NUMBER"}]}]}'
    )))
  )
)

# Artefatos JSON com macro e o total de linhas que cada macro deve devolver
artefatosJson <- tribble(
  ~objeto, ~linhas, ~conteudo,
  "LOG_PIPELINE_ENVIRONMENT", 3L, str_c(
    '{"Username":"pf","PID":10,"platform":{"version":"R"},',
    '"packages":[{"package":"cli"},{"package":"glue"}],',
    '"Server":[{"Campo":"CPU(s)","Valor":"8"}]}'
  ),
  "LOG_PIPELINE_MANIFEST", 2L, '[{"name":"a","command":"1"},{"name":"b","command":"2"}]',
  "LOG_PIPELINE_METADATA", 2L, str_c(
    '[{"name":"a","path":["a.txt"],"children":["a_1","a_2"]},',
    '{"name":"b","path":null,"children":null}]'
  ),
  "LOG_PIPELINE_PROGRESS", 2L, str_c(
    '[{"name":"a","progress":"completed"},{"name":"b","progress":"skipped"}]'
  ),
  "LOG_NODE_RUN_TELEMETRY", 2L, str_c(
    '{"timestamp":"2026-03-01T10:00:00-03:00",',
    '"metrics":{"nodes":[{"name":"a","cpu":1.5},{"name":"a","cpu":2.5}]}}'
  ),
  "TUNE_MODEL_XGBOOST_BINARY_LOGISTIC", 2L, str_c(
    '{"candidates":[{"candidate_id":1,"score":0.7},{"candidate_id":2,"score":0.8}],',
    '"best":{"candidate_id":2,"score":0.8}}'
  ),
  "EVALUATE_MODEL_PERFORMANCE_BINARY", 2L, str_c(
    '{"threshold":0.5,"metrics":[{"metric_description":"PR_AUC","metric_value":0.6},',
    '{"metric_description":"ROC_AUC","metric_value":0.8}]}'
  ),
  "EVALUATE_MODEL_FEATURE_IMPORTANCE_XGBOOST", 2L, str_c(
    '[{"feature":"Idade","gain":0.7},{"feature":"Montante_SFN","gain":0.3}]'
  ),
  "SELECT_FEATURES_FILTER", 4L, str_c(
    '{"numeric_features":["Montante_SFN","Idade","InexistenteNaStore"],',
    '"categorical_features":{"EstadoCivil":["1","2"]},',
    '"filters":[{"method_name":"CORRELATION_FILTER","removed":["Montante_BAN"]}]}'
  )
)
pwalk(
  .l = list(
    idArtefato = seq_len(nrow(artefatosJson)),
    objeto = artefatosJson$objeto,
    conteudo = map(artefatosJson$conteudo, charToRaw)
  ),
  .f = InserirArtefato,
  armazenamento = "JSON"
)

# Artefatos sem macro: texto com acentos e quebras de linha, e binario com todos os bytes
conteudoTexto <- enc2utf8("<!DOCTYPE html>\r\n<p>Relat\u00f3rio \"v\u00e1lido\" \u20ac</p>\n")
conteudoBinario <- as.raw(c(0:255, 0L, 13L, 10L))
InserirArtefato(21L, "POINTBLANK_INFO", "TEXT", charToRaw(conteudoTexto))
InserirArtefato(22L, "VETIVER_MODEL_CARD", "RAW", conteudoBinario)

#### Testes ####
# Predicao no ultimo dia do mes: quem consentiu nesse dia sai, quem consentiu depois fica
test_that("Filter_PREDICTION no ultimo dia do mes, no fuso de Sao Paulo", {
  expect_equal(Sys.getenv("TZ"), "America/Sao_Paulo")
  walk(
    .x = c("INFLOW", "OUTFLOW"),
    .f = \(evento){
      ExecutarTeste(glue(
        "CREATE TABLE OF_HIST_PRIMEIRO_CONSENT_{evento} AS ",
        "SELECT 1 AS SEQUENCIA_CLIENTE, DATE '2026-09-30' AS PRIMEIRO_CONSENT_{evento} ",
        "FROM DUAL UNION ALL SELECT 2, DATE '2026-10-01' FROM DUAL"
      ))
      sys.source(
        file = file.path(
          Sys.getenv("PF_TEST_REPO"), str_c("gpc.predictive.of_", str_to_lower(evento)),
          "Funcoes", "Filter_PREDICTION.R"
        ),
        envir = globalenv()
      )
      predicoesFiltradas <- Filter_PREDICTION(
        predictionScores = tibble(SEQUENCIA_CLIENTE = 1:3, TARGET_PROB = 0.5),
        table_TARGET = "IM_ML_TARGET_TESTE",
        dataTargetLimit = "2026-09-30"
      )
      expect_equal(predicoesFiltradas$SEQUENCIA_CLIENTE, 2:3)
    }
  )
})

# As 11 macros sao criadas pelos templates e ficam validas
test_that("Macros VW_ML_* criadas pelos templates", {
  nomesMacros <- list.files(
    path = Sys.getenv("R_DIR_TEMPLATE"),
    pattern = "^oracle_create_function_VW_ML_.*\\.sql\\.template$"
  ) |>
    str_remove("^oracle_create_function_") |>
    str_remove("\\.sql\\.template$")
  expect_setequal(
    nomesMacros,
    c(
      "VW_ML_FEATURE_LINEAGE", "VW_ML_MODEL_PREDICTION",
      str_c("VW_ML_MODEL_ARTIFACT_", artefatosJson$objeto)
    )
  )
  walk(
    .x = nomesMacros,
    .f = \(nomeMacro) DbExecuteTemplate(
      fileTemplate = as.character(glue("oracle_create_function_{nomeMacro}.sql")),
      tagsTemplate = list(tag_function_name = nomeMacro)
    )
  )
  macrosCriadas <- dbGetQuery(
    conn = ConexaoTeste(),
    statement = paste(
      "SELECT OBJECT_NAME FROM USER_OBJECTS",
      "WHERE OBJECT_TYPE = 'FUNCTION' AND STATUS = 'VALID'"
    )
  )$OBJECT_NAME
  expect_setequal(macrosCriadas, nomesMacros)
})

# Features do cliente com a lineage da coluna documentada
test_that("DbQuery_ML_FEATURE e DbQuery_VW_ML_FEATURE_LINEAGE", {
  features <- DbQuery_ML_FEATURE(
    dataReferencia = "2026-03-01", landmarkWindow = 12, summaryWindow = 1,
    sequenciaCliente = 1, featureStore = TRUE, featureLineage = TRUE
  )
  idade <- filter(features, FEATURE_NAME == "Idade")
  expect_equal(nrow(idade), 1L)
  expect_equal(as.numeric(idade$FEATURE_VALUE), 40)
  expect_equal(idade$TAG_ID, "TAG_TESTE")
  expect_equal(anyDuplicated(features$FEATURE_NAME), 0L)

  # Cliente inexistente nao traz linhas
  semCliente <- DbQuery_ML_FEATURE(
    dataReferencia = "2026-03-01", landmarkWindow = 12, summaryWindow = 1,
    sequenciaCliente = 99, featureStore = TRUE
  )
  expect_equal(nrow(semCliente), 0L)

  # Lineage aberta em colunas, com e sem o nome
  lineage <- DbQuery_VW_ML_FEATURE_LINEAGE(
    dataReferencia = "2026-03-01", landmarkWindow = 12, summaryWindow = 1
  )
  lineageNomeada <- DbQuery_VW_ML_FEATURE_LINEAGE(
    dataReferencia = "2026-03-01", landmarkWindow = 12, summaryWindow = 1,
    lineageName = "GENERATE_FEATURE_TESTE"
  )
  expect_equal(unique(lineage$TAG_ID), "TAG_TESTE")
  expect_equal(unique(lineage$CONTRACT_JOB_NAME), "teste")
  expect_equal(nrow(lineageNomeada), nrow(lineage))
})

# Registro do modelo com target, predicao e artefatos JSON
test_that("DbQuery_ML_MODEL", {
  modelo <- DbQuery_ML_MODEL(
    targetModel = "OF_INFLOW", predictionHorizon = 3, dataReferencia = "2026-03-01",
    landmarkWindow = 12, summaryWindow = 1, sequenciaCliente = 1,
    modelTarget = TRUE, modelPrediction = TRUE
  )
  expect_setequal(modelo$ORIGEM, c("TARGET", "PREDICTION"))

  # Dois nomes de artefato, ligados a partir da posicao 9
  doisArtefatos <- c("LOG_PIPELINE_METADATA", "SELECT_FEATURES_FILTER")
  artefatos <- DbQuery_ML_MODEL(
    targetModel = "OF_INFLOW", predictionHorizon = 3, dataReferencia = "2026-03-01",
    landmarkWindow = 12, summaryWindow = 1, sequenciaCliente = 1,
    modelArtifact = doisArtefatos
  )
  expect_equal(artefatos$ARTIFACT_OBJECT, doisArtefatos)

  # Todos os artefatos: so os de armazenamento JSON
  todosArtefatos <- DbQuery_ML_MODEL(
    targetModel = "OF_INFLOW", predictionHorizon = 3, dataReferencia = "2026-03-01",
    landmarkWindow = 12, summaryWindow = 1, sequenciaCliente = 1, modelArtifact = TRUE
  )
  expect_setequal(todosArtefatos$ARTIFACT_OBJECT, artefatosJson$objeto)
})

# Faixa de risco e features do modelo, uma linha por cliente
test_that("DbQuery_ML_MODEL_PREDICTION", {
  predicoes <- DbQuery_ML_MODEL_PREDICTION(
    targetModel = "OF_INFLOW", predictionHorizon = 3, dataReferencia = "2026-06-01"
  )
  expect_equal(
    predicoes |>
      select(all_of(names(predicoesEsperadas))) |>
      mutate(across(c(SEQUENCIA_CLIENTE, TARGET_LEVEL), as.integer)),
    predicoesEsperadas
  )

  # Features do modelo que existem na store, na ordem da tabela e da geracao da predicao
  comFeatures <- DbQuery_ML_MODEL_PREDICTION(
    targetModel = "OF_INFLOW", predictionHorizon = 3, dataReferencia = "2026-06-01",
    featureStore = TRUE
  )
  expect_equal(
    setdiff(names(comFeatures), names(predicoes)),
    c("EstadoCivil", "Idade", "Montante_SFN")
  )
  expect_equal(as.numeric(comFeatures$Idade), c(41, 52, NA))

  # Um cliente
  umCliente <- DbQuery_ML_MODEL_PREDICTION(
    targetModel = "OF_INFLOW", predictionHorizon = 3, dataReferencia = "2026-06-01",
    sequenciaCliente = 3
  )
  expect_equal(umCliente$TARGET_INDICATOR_RYG, "Vermelho")
})

# Cada macro de artefato devolve uma linha por item do JSON
test_that("DbQuery_VW_ML_MODEL_ARTIFACT", {
  artefatosAbertos <- map(
    .x = set_names(artefatosJson$objeto),
    .f = \(artifactObject) DbQuery_VW_ML_MODEL_ARTIFACT(
      artifactObject = artifactObject, targetModel = "OF_INFLOW", predictionHorizon = 3,
      dataReferencia = "2026-03-01", landmarkWindow = 12, summaryWindow = 1
    )
  )
  expect_equal(unname(map_int(artefatosAbertos, nrow)), artefatosJson$linhas)

  # Listas nulas no JSON vem NULL, e nao o texto 'null'
  metadados <- arrange(artefatosAbertos$LOG_PIPELINE_METADATA, TARGET_NAME)
  expect_equal(is.na(metadados$TARGET_PATH), c(FALSE, TRUE))
  expect_equal(is.na(metadados$TARGET_CHILDREN), c(FALSE, TRUE))
  expect_equal(fromJSON(metadados$TARGET_PATH[1L]), "a.txt")
  expect_equal(fromJSON(metadados$TARGET_CHILDREN[1L]), c("a_1", "a_2"))

  # Nome invalido e artefato sem macro interrompem
  walk(
    .x = c("X; DROP", "POINTBLANK_INFO"),
    .f = \(artifactObject) expect_error(
      DbQuery_VW_ML_MODEL_ARTIFACT(
        artifactObject = artifactObject, targetModel = "OF_INFLOW", predictionHorizon = 3,
        dataReferencia = "2026-03-01", landmarkWindow = 12, summaryWindow = 1
      ),
      "macro"
    )
  )
})

# Extracao igual ao conteudo gravado, byte a byte
test_that("DbExtract_ML_MODEL_ARTIFACT", {
  conteudos <- map(
    .x = c("POINTBLANK_INFO", "LOG_PIPELINE_ENVIRONMENT", "VETIVER_MODEL_CARD", "INEXISTENTE"),
    .f = \(artifactObject) DbExtract_ML_MODEL_ARTIFACT(
      artifactObject = artifactObject, targetModel = "OF_INFLOW", predictionHorizon = 3,
      dataReferencia = "2026-03-01", landmarkWindow = 12, summaryWindow = 1
    )
  )
  expect_identical(charToRaw(conteudos[[1L]]), charToRaw(conteudoTexto))
  expect_identical(charToRaw(conteudos[[2L]]), charToRaw(artefatosJson$conteudo[1L]))
  expect_identical(conteudos[[3L]], conteudoBinario)
  expect_null(conteudos[[4L]])
})

#### Limpeza ####
# Remove as tabelas e as macros do teste e fecha a conexao
RemoverObjetosTeste()
dbDisconnect(ConexaoTeste())

####
## Fim
#
