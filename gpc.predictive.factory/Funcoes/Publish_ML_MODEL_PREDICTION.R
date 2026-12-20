#' @title Publicar as Predições e as Faixas de Risco
#'
#' @usage
#' Publish_ML_MODEL_PREDICTION(
#'   modelRegistry,
#'   featureGeneration,
#'   predictionResults,
#'   dataPredicao
#' )
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Grava em `ML_MODEL_PREDICTION` a probabilidade e a classe preditas de cada cliente, com
#' a faixa de risco (verde, amarela ou vermelha) em `PREDICTION_DETAILS`, no formato JSON.
#'
#' @details
#' A faixa de risco usa o limiar \eqn{t} da opção `predy_positive_class_threshold` (padrão
#' 0,5) e a mediana \eqn{m} das probabilidades iguais ou maiores que \eqn{t}:
#'
#' | Faixa | Condição | `TARGET_LEVEL` |
#' |:---|:---|:---:|
#' | Verde | \eqn{p < t} | 1 |
#' | Amarelo | \eqn{t \le p < m} | 2 |
#' | Vermelho | \eqn{p \ge m} | 3 |
#'
#' `PREDICTION_DETAILS` recebe, para cada cliente, um objeto JSON com `TARGET_LEVEL`,
#' `TARGET_INDICATOR_RYG` e `TARGET_MEDIAN_SIM` (a mediana \eqn{m}). Os registros
#' anteriores do mesmo modelo são substituídos.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(Publish_ML_MODEL_PREDICTION, prefix = "##", code = FALSE,
#'   narrow = TRUE), "Publish_ML_MODEL_PREDICTION_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(Publish_ML_MODEL_PREDICTION, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "Publish_ML_MODEL_PREDICTION_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto e revista na versão 0.2.0 (gravação em
#' `im` com identificadores provisórios), em estágio homologado.
#'
#' @section Efeitos Colaterais:
#' - remove e insere os registros do modelo em `im.ML_MODEL_PREDICTION`.
#'
#' @param modelRegistry Inteiro com o identificador provisório do modelo.
#' @param featureGeneration Inteiro com `ID_ML_FEATURE_GENERATION` da geração de predição.
#' @param predictionResults Tibble produzida por `PredictModel()`, com
#'   `SEQUENCIA_CLIENTE`, `TARGET_PRED` e `TARGET_PROB`.
#' @param dataPredicao Data de referência das features de predição
#'   (`dataPredictionFeatures`).
#'
#' @returns Número de registros gravados, invisível.
#'
#' @family Publicação do Modelo
#'
#' @seealso \code{\link{PredictModel}}, \code{\link{BuildPipelinePublication}}
#'
#' @references
#' Brito, J. B. G. et al. (2024). A framework to improve churn prediction performance in
#' retail banking. Financial Innovation, 10, 17.
#' \url{https://doi.org/10.1186/s40854-023-00558-3}
#'
#' @examples
#' \dontrun{
#' Publish_ML_MODEL_PREDICTION(
#'   modelRegistry = modelRegistry,
#'   featureGeneration = featureGenerationPredicao,
#'   predictionResults = predictionResults,
#'   dataPredicao = dataPredictionFeatures
#' )
#' }
#'
#' @importFrom DBI dbExecute
#' @importFrom duckdb duckdb_register duckdb_unregister
#' @importFrom lubridate floor_date
#' @importFrom stats median
#' @importFrom stringr str_c
#' @importFrom tibble tibble
#'
#' @export
Publish_ML_MODEL_PREDICTION <- function(
    modelRegistry,
    featureGeneration,
    predictionResults,
    dataPredicao
){

  ## Faixas de risco
  # Limiar e mediana das probabilidades acima dele
  limiar <- GetOption("predy_positive_class_threshold")
  probabilidade <- predictionResults$TARGET_PROB
  mediana <- stats::median(probabilidade[probabilidade >= limiar], na.rm = TRUE)
  if(is.na(mediana)) mediana <- 1

  # Nivel e indicador de cada cliente
  nivel <- ifelse(probabilidade < limiar, 1L, ifelse(probabilidade < mediana, 2L, 3L))
  indicador <- c("Verde", "Amarelo", "Vermelho")[nivel]

  # Detalhes da predicao em JSON
  detalhes <- stringr::str_c(
    '{"TARGET_LEVEL":', nivel,
    ',"TARGET_INDICATOR_RYG":"', indicador,
    '","TARGET_MEDIAN_SIM":', round(mediana, 6L), '}'
  )

  ## Montagem dos registros
  # Uma linha por cliente
  registros <- tibble::tibble(
    ID_ML_MODEL_REGISTRY = as.integer(modelRegistry),
    ID_ML_FEATURE_GENERATION = as.integer(featureGeneration),
    DATA_REFERENCIA = lubridate::floor_date(as.Date(dataPredicao), unit = "month"),
    SEQUENCIA_CLIENTE = predictionResults$SEQUENCIA_CLIENTE,
    PREDICTION_VALUE = round(probabilidade, 6L),
    PREDICTION_CLASS = as.character(predictionResults$TARGET_PRED),
    PREDICTION_DETAILS = detalhes
  )

  ## Gravacao
  # Substitui os registros do modelo
  DBI::dbExecute(
    conn = DuckdbConnection(),
    statement = DuckdbBindParams("DELETE FROM im.ML_MODEL_PREDICTION WHERE ID_ML_MODEL_REGISTRY = ?", list(as.integer(modelRegistry)))
  )
  # Registra a tibble como tabela temporaria do DuckDB e grava as predicoes em im
  duckdb::duckdb_register(conn = DuckdbConnection(), name = "TMP_ML_MODEL_PREDICTION", df = registros)
  on.exit(duckdb::duckdb_unregister(conn = DuckdbConnection(), name = "TMP_ML_MODEL_PREDICTION"), add = TRUE)
  qtdRegistros <- DBI::dbExecute(
    conn = DuckdbConnection(),
    statement = "INSERT INTO im.ML_MODEL_PREDICTION BY NAME SELECT * FROM TMP_ML_MODEL_PREDICTION"
  )

  ## Retorno
  # Retorna o numero de registros
  return(invisible(qtdRegistros))
}
####
## Fim
#
