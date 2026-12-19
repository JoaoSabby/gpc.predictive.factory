#' @title Calcular as Predições do Modelo
#'
#' @usage
#' PredictModel(fileModel, predictionData, selectFeaturesFilter)
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Aplica o modelo XGBoost à matriz de predição de `im.PREDICTION_DATA` e devolve, por
#' cliente, a probabilidade do evento e a classe predita.
#'
#' @details
#' A matriz é lida por Arrow (`FetchModelMatrix()`) com todas as colunas exceto
#' `SEQUENCIA_CLIENTE`, já na ordem da projeção do filtro de features. A conferência do
#' número de colunas com `feature_count` protege contra divergência entre treino e
#' predição.
#'
#' A classe é atribuída por `PredictModelXGBoost()` com o ponto de corte da opção
#' `predy_positive_class_threshold`. As faixas de risco (verde, amarelo e vermelho) são
#' calculadas na publicação (`Publish_ML_MODEL_PREDICTION()`).
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(PredictModel, prefix = "##", code = FALSE,
#'   narrow = TRUE), "PredictModel_fluxo")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto e revista na versão 0.2.0 (leitura de
#' `im.PREDICTION_DATA` por Arrow), em estágio homologado.
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(PredictModel, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "PredictModel_dependencias")`
#'
#' @param fileModel Caminho do arquivo do modelo, devolvido por `FitModel()`.
#' @param predictionData Nome da tabela em `im` devolvido por `PredictModelData()`.
#' @param selectFeaturesFilter Lista devolvida por `SelectFeatures()`.
#'
#' @returns Data frame com `SEQUENCIA_CLIENTE`, `TARGET_PRED` (fator com níveis `"Sim"` e
#'   `"Nao"`) e `TARGET_PROB` (probabilidade do evento).
#'
#' @family Predição
#'
#' @seealso \code{\link{PredictModelData}}, \code{\link{LoadModelXGBoost}},
#'   \code{\link{Publish_ML_MODEL_PREDICTION}}
#'
#' @references
#' Chen, T., & Guestrin, C. (2016). XGBoost: A Scalable Tree Boosting System.
#' Proceedings of the 22nd ACM SIGKDD, 785-794.
#' \url{https://doi.org/10.1145/2939672.2939785}
#'
#' @examples
#' \dontrun{
#' predictionResults <- PredictModel(fileModel, "PREDICTION_DATA", selectFeaturesFilter)
#' }
#'
#' @importFrom dplyr transmute
#'
#' @export
PredictModel <- function(fileModel, predictionData, selectFeaturesFilter){
  ## Modelo e matriz de predicao
  # Carrega o modelo e le a matriz por Arrow
  fittedModel <- LoadModelXGBoost(fileModel)
  matriz <- FetchModelMatrix(
    tabela = predictionData,
    projectionSql = "* EXCLUDE (SEQUENCIA_CLIENTE)",
    colunasChave = "SEQUENCIA_CLIENTE"
  )
  # Garante que a matriz de predicao tenha as mesmas features do modelo ajustado
  if(ncol(matriz$features) != selectFeaturesFilter$feature_count){
    stop("Matriz de predicao diverge do filtro de features do modelo", call. = FALSE)
  }

  ## Predicao
  # Classe e probabilidade por cliente
  predictingResults <- PredictModelXGBoost(
    data = BuildDMatrixXGBoost(modelMatrix = matriz, balancear = FALSE),
    model = fittedModel,
    positive = "Sim",
    negative = "Nao",
    probClassThreshold = GetOption("predy_positive_class_threshold")
  ) |>
    transmute(
      SEQUENCIA_CLIENTE = matriz$SEQUENCIA_CLIENTE,
      TARGET_PRED = .pred_class,
      TARGET_PROB = .pred_positive
    )

  ## Retorno
  # Retorna as predicoes
  return(predictingResults)
}
####
## Fim
#
