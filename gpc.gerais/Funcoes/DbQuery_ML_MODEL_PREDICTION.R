#' @title Consultar as Predições de um Modelo com a Faixa de Risco e as Features
#'
#' @usage
#' DbQuery_ML_MODEL_PREDICTION(targetModel, predictionHorizon, dataReferencia,
#'   sequenciaCliente = NULL, featureStore = FALSE)
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' Consulta no Oracle Database as predições de um modelo em um mês pela macro de tabela
#' `VW_ML_MODEL_PREDICTION`, com o JSON de `PREDICTION_DETAILS` aberto em colunas
#' (nível, faixa de risco RYG e mediana), e devolve um tibble com uma linha por cliente.
#' Com `featureStore = TRUE`, junta as features da `ML_FEATURE_STORE` que o modelo usa.
#' Os filtros vão como bind variables, então consultas de meses ou clientes diferentes
#' reusam o mesmo cursor.
#'
#' @details
#' O modelo é escolhido pelo target e pelo horizonte de predição do registro
#' (`ML_MODEL_REGISTRY`), e o mês pela data de referência da predição. Sem
#' `sequenciaCliente`, vêm todos os clientes pontuados no mês.
#'
#' | Coluna | Conteúdo |
#' |---|---|
#' | `ID_ML_MODEL_REGISTRY`, `TARGET_MODEL`, `PREDICTION_HORIZON` | modelo |
#' | `ID_ML_FEATURE_GENERATION`, `DATA_REFERENCIA` | geração de features da predição |
#' | `SEQUENCIA_CLIENTE` | cliente |
#' | `PREDICTION_VALUE`, `PREDICTION_CLASS` | probabilidade do XGBoost e classe |
#' | `TARGET_LEVEL`, `TARGET_INDICATOR_RYG`, `TARGET_MEDIAN_SIM` | nível (1 a 3), faixa (`Verde`, `Amarelo`, `Vermelho`) e mediana |
#'
#' Com o bloco `featureStore`, as features usadas pelo modelo são lidas do artefato
#' `SELECT_FEATURES_FILTER` de cada modelo encontrado: as numéricas (`numeric_features`)
#' e as categóricas (nomes de `categorical_features`, antes do one-hot). Só entram as que
#' existem como coluna da `ML_FEATURE_STORE`, com o tipo original, e a junção usa a
#' geração, o mês e o cliente da predição. Se mais de um modelo pontuou o mês, as colunas
#' são a união das features dos modelos.
#'
#' A data vai como texto `AAAA-MM-DD` e é convertida no SQL por `TO_DATE`, ainda como
#' bind variable, para não depender do fuso da sessão do R e do Oracle.
#'
#' @section Funções Chamadas:
#' ```{mermaid}
#' flowchart LR
#'   DbQuery_ML_MODEL_PREDICTION --> TemplateRender
#'   DbQuery_ML_MODEL_PREDICTION --> ConexaoDB
#'   DbQuery_ML_MODEL_PREDICTION --> dbGetQuery
#'   DbQuery_ML_MODEL_PREDICTION --> fromJSON
#' ```
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(DbQuery_ML_MODEL_PREDICTION, code = FALSE),
#'   "DbQuery_ML_MODEL_PREDICTION_fluxo")`
#'
#' @param targetModel Vetor de caracteres de comprimento 1 com o target do modelo.
#' @param predictionHorizon Inteiro de comprimento 1 com o horizonte de predição.
#' @param dataReferencia `Date` de comprimento 1 com o mês de referência da predição.
#' @param sequenciaCliente Inteiro de comprimento 1 com o cliente, ou `NULL` (padrão)
#'   para todos os clientes do mês.
#' @param featureStore Lógico: junta as features que o modelo usa (padrão: `FALSE`).
#'
#' @returns Tibble com uma linha por cliente e modelo, ordenado pelo modelo e pelo
#'   cliente; zero linhas quando não há predição para os filtros.
#'
#' @author
#' {{< include /docs/authors.qmd >}}
#'
#' @examples
#' \dontrun{
#' predicoes <- DbQuery_ML_MODEL_PREDICTION(
#'   targetModel = "OF_INFLOW",
#'   predictionHorizon = 3L,
#'   dataReferencia = as.Date("2026-11-01"),
#'   sequenciaCliente = 12345L,
#'   featureStore = TRUE
#' )
#' }
#'
#' @seealso \code{\link{DbQuery_ML_MODEL}}, \code{\link{DbQuery_ML_FEATURE}},
#'   \code{\link{DbExtract_ML_MODEL_ARTIFACT_SELECT_FEATURES_FILTER}}
#'
#' @references
#' Oracle. Database PL/SQL Language Reference 19c: SQL_MACRO Clause.
#' \url{https://docs.oracle.com/en/database/oracle/oracle-database/19/lnpls/SQL_MACRO-clause.html}
#'
#' @importFrom DBI dbGetQuery
#' @importFrom jsonlite fromJSON
#'
#' @export
DbQuery_ML_MODEL_PREDICTION <- function(targetModel, predictionHorizon, dataReferencia,
  sequenciaCliente = NULL, featureStore = FALSE){

  ## Validacao
  # Cada filtro deve ter um unico valor
  filtros <- list(targetModel, predictionHorizon, dataReferencia)
  isFiltroUnico <- all(lengths(filtros) == 1L) && !anyNA(unlist(filtros))

  # O cliente e nulo ou um unico valor
  isClienteValido <- is.null(sequenciaCliente) ||
    (length(sequenciaCliente) == 1L && !is.na(sequenciaCliente))

  # Interrompe quando algum filtro nao tem valor unico
  if(!isFiltroUnico || !isClienteValido){
    cli::cli_abort("Os filtros da DbQuery_ML_MODEL_PREDICTION devem ter um único valor, sem NA.")
  }

  # Interrompe quando o bloco nao e TRUE ou FALSE
  if(!rlang::is_bool(featureStore)){
    cli::cli_abort("featureStore deve ser TRUE ou FALSE.")
  }

  # Cliente nulo vai como NULL para a macro trazer todos
  if(is.null(sequenciaCliente)){
    sequenciaCliente <- NA_integer_
  }

  # Filtros como bind variables posicionais, na ordem da macro
  bindValores <- tibble::tibble(
    targetModel = as.character(targetModel),
    predictionHorizon = as.integer(predictionHorizon),
    dataReferencia = as.character(as.Date(dataReferencia)),
    sequenciaCliente = as.integer(sequenciaCliente)
  )

  ## Features do modelo
  # Sem o bloco, a consulta nao junta a feature store
  colunasFeature <- ""
  juncaoFeature <- ""

  # Artefatos SELECT_FEATURES_FILTER dos modelos que pontuaram o mes
  if(featureStore){
    filtrosSelecao <- DBI::dbGetQuery(
      conn = ConexaoDB(),
      statement = paste(
        "SELECT JSON_SERIALIZE(a.CONTENT_JSON RETURNING CLOB) AS CONTENT_JSON",
        "FROM ML_MODEL_ARTIFACT a JOIN ML_LIBRARY_ARTIFACT b",
        "ON b.ID_ML_LIBRARY_ARTIFACT = a.ID_ML_LIBRARY_ARTIFACT",
        "WHERE b.ARTIFACT_OBJECT = 'SELECT_FEATURES_FILTER'",
        "AND a.ID_ML_MODEL_REGISTRY IN (SELECT ID_ML_MODEL_REGISTRY FROM",
        "VW_ML_MODEL_PREDICTION(:1, :2, TO_DATE(:3, 'YYYY-MM-DD'), :4))"
      ),
      data = bindValores
    )

    # Features numericas e categoricas de cada artefato, unidas entre os modelos
    nomesModelo <- purrr::map(
      .x = filtrosSelecao$CONTENT_JSON,
      .f = \(conteudoJson){
        filtro <- jsonlite::fromJSON(conteudoJson, simplifyVector = FALSE)
        nomes <- c(unlist(filtro$numeric_features), names(filtro$categorical_features))
        return(nomes)
      }
    ) |>
      unlist(use.names = FALSE) |>
      collapse::funique()

    # Colunas de feature da store, na ordem da tabela
    colunasStore <- DBI::dbGetQuery(
      conn = ConexaoDB(),
      statement = paste(
        "SELECT COLUMN_NAME FROM USER_TAB_COLUMNS",
        "WHERE TABLE_NAME = 'ML_FEATURE_STORE'",
        "AND COLUMN_NAME NOT IN ('ID_ML_FEATURE_GENERATION', 'DATA_REFERENCIA',",
        "'SEQUENCIA_CLIENTE') ORDER BY COLUMN_ID"
      )
    )$COLUMN_NAME

    # Features do modelo que existem na store
    nomesFeatures <- colunasStore[colunasStore %in% nomesModelo]

    # Colunas e juncao com a store pela chave primaria
    if(length(nomesFeatures) > 0L){
      colunasFeature <- paste(glue::glue(", s.\"{nomesFeatures}\""), collapse = "")
      juncaoFeature <- paste(
        "  LEFT JOIN ML_FEATURE_STORE s",
        "    ON s.ID_ML_FEATURE_GENERATION = p.ID_ML_FEATURE_GENERATION",
        "   AND s.DATA_REFERENCIA = p.DATA_REFERENCIA",
        "   AND s.SEQUENCIA_CLIENTE = p.SEQUENCIA_CLIENTE",
        sep = "\n"
      )
    }
  }

  ## Consulta
  # Monta a consulta pelo template
  consulta <- TemplateRender(
    fileTemplate = "oracle_select_ML_MODEL_PREDICTION.sql",
    tagsTemplate = list(
      tag_feature_columns = colunasFeature,
      tag_feature_join = juncaoFeature
    )
  )

  # Executa a consulta com os filtros como bind variables posicionais
  predicoes <- DBI::dbGetQuery(
    conn = ConexaoDB(),
    statement = consulta,
    data = bindValores
  ) |>
    tibble::as_tibble()

  ## Retorno
  # Predicoes do modelo no mes
  return(predicoes)
}
####
## Fim
#
