#' @title Preparar a Base de Predição com o Filtro de Features do Modelo
#'
#' @usage
#' PredictModelData(featureStore, featureGeneration, selectFeaturesFilter)
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Grava em `im.PREDICTION_DATA` a matriz de predição: a feature store da geração de
#' predição, com a mesma missing values imputation do treino e a mesma projeção SQL do
#' artefato `SELECT_FEATURES_FILTER`.
#'
#' @details
#' ```sql
#' CREATE OR REPLACE TABLE im.PREDICTION_DATA AS
#' SELECT SEQUENCIA_CLIENTE, <projection_sql>
#' FROM (SELECT <imputação> FROM im.ML_FEATURE_STORE
#'       WHERE ID_ML_FEATURE_GENERATION = <featureGeneration>)
#' ```
#'
#' Reaplicar a projeção guardada garante que a matriz de predição tenha as mesmas
#' colunas, na mesma ordem, que a matriz de treino. Uma categoria ausente no treino
#' resulta em zero em todas as indicadoras da feature; uma categoria do treino ausente
#' na predição resulta em uma indicadora constante zero. Nenhuma estatística é
#' recalculada na base de predição, o que evita data leakage e mantém o modelo
#' reprodutível a partir do artefato.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(PredictModelData, prefix = "##", code = FALSE,
#'   narrow = TRUE), "PredictModelData_fluxo")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.2.0 do projeto, em substituição a
#' `ConsolidatePredictionData()`, em estágio homologado.
#'
#' @section Efeitos Colaterais:
#' - recria a tabela `im.PREDICTION_DATA`.
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(PredictModelData, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "PredictModelData_dependencias")`
#'
#' @param featureStore Resultado do node `featureStorePredicao`. Não é usado no corpo da
#'   função: estabelece a dependência no grafo do `targets`.
#' @param featureGeneration Inteiro com `ID_ML_FEATURE_GENERATION` da geração de
#'   predição.
#' @param selectFeaturesFilter Lista devolvida por `SelectFeatures()`.
#'
#' @returns Vetor de caracteres `"PREDICTION_DATA"`, nome da tabela em `im`.
#'
#' @family Predição
#'
#' @seealso \code{\link{SelectFeatures}}, \code{\link{BuildImputationSelect}},
#'   \code{\link{PredictModel}}
#'
#' @references
#' Kaufman, S., Rosset, S., Perlich, C., & Stitelman, O. (2012). Leakage in data mining:
#' Formulation, detection, and avoidance. ACM Transactions on Knowledge Discovery from
#' Data, 6(4), 15.
#' \url{https://doi.org/10.1145/2382577.2382579}
#'
#' @examples
#' \dontrun{
#' PredictModelData(featureStorePredicao, -202610L, selectFeaturesFilter)
#' }
#'
#' @importFrom DBI dbExecute
#' @importFrom glue glue
#'
#' @export
PredictModelData <- function(featureStore, featureGeneration, selectFeaturesFilter){
  ## Imputacao da feature store
  # Mesmas regras do treino
  selecao <- BuildImputationSelect(
    tabela = "ML_FEATURE_STORE",
    colunasPreservadas = c("ID_ML_FEATURE_GENERATION", "DATA_REFERENCIA", "SEQUENCIA_CLIENTE")
  )

  ## Projecao do filtro de features
  # Grava a matriz de predicao
  DBI::dbExecute(
    conn = DuckdbConnection(),
    statement = glue::glue("
      CREATE OR REPLACE TABLE im.PREDICTION_DATA AS
      SELECT SEQUENCIA_CLIENTE,
        {selectFeaturesFilter$projection_sql}
      FROM (
        SELECT {paste(selecao, collapse = ', ')}
        FROM im.ML_FEATURE_STORE
        WHERE ID_ML_FEATURE_GENERATION = {as.integer(featureGeneration)}
      )
    ")
  )

  ## Retorno
  # Retorna o nome da tabela em im
  return("PREDICTION_DATA")
}
####
## Fim
#
