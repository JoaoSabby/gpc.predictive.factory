#' @title Avaliar o Desempenho do Modelo no Holdout
#'
#' @usage
#' EvaluateModel(fileModel, splitSet, selectFeaturesFilter)
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Carrega o modelo XGBoost ajustado, aplica-o à porção de holdout (`TEST`) de
#' `im.SPLIT_SET` e calcula as métricas de desempenho binário definidas em
#' `EvaluateModelBinary`.
#'
#' @details
#' 1. carrega o modelo com `LoadModelXGBoost()`;
#' 1. lê o holdout com a projeção do filtro de features (`FetchModelMatrix()`), sem
#'     balanceamento;
#' 1. aplica `PredictModelXGBoost()` com o ponto de corte da opção
#'     `predy_positive_class_threshold`;
#' 1. calcula as métricas com `"Sim"` como classe positiva (`event_level = "first"`).
#'
#' O holdout não participa da feature selection, do tuning nem do ajuste; as métricas
#' refletem a distribuição observada das classes.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(EvaluateModel, prefix = "##", code = FALSE,
#'   narrow = TRUE), "EvaluateModel_fluxo")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto e revista na versão 0.2.0 (holdout lido
#' de `im.SPLIT_SET`), em estágio homologado.
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(EvaluateModel, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "EvaluateModel_dependencias")`
#'
#' @param fileModel Caminho do arquivo do modelo, devolvido por `FitModel()`.
#' @param splitSet Nome da tabela em `im` devolvido por `ResampleDataModel()`.
#' @param selectFeaturesFilter Lista devolvida por `SelectFeatures()`.
#'
#' @returns Data frame com `METRIC` e `ESTIMATE`.
#'
#' @family Modelagem
#'
#' @seealso \code{\link{EvaluateModelBinary}}, \code{\link{PredictModelXGBoost}},
#'   \code{\link{Publish_ML_MODEL_ARTIFACT}}
#'
#' @references
#' Saito, T., & Rehmsmeier, M. (2015). The Precision-Recall Plot Is More Informative
#' than the ROC Plot When Evaluating Binary Classifiers on Imbalanced Datasets. PLOS ONE,
#' 10(3), e0118432.
#' \url{https://doi.org/10.1371/journal.pone.0118432}
#'
#' @examples
#' \dontrun{
#' EvaluateModel(fileModel, "SPLIT_SET", selectFeaturesFilter)
#' }
#'
#' @importFrom dplyr transmute
#'
#' @export
EvaluateModel <- function(fileModel, splitSet, selectFeaturesFilter){
  ## Modelo e holdout
  # Carrega o modelo e le a porcao TEST
  fittedModel <- LoadModelXGBoost(fileModel)
  holdout <- FetchModelMatrix(
    tabela = splitSet,
    projectionSql = selectFeaturesFilter$projection_sql,
    condicao = "SPLIT_ROLE = 'TEST'"
  )

  ## Predicao e metricas
  # Classe e probabilidade da classe positiva
  performanceResult <- PredictModelXGBoost(
    data = BuildDMatrixXGBoost(modelMatrix = holdout, balancear = FALSE),
    model = fittedModel,
    positive = "Sim",
    negative = "Nao",
    probClassThreshold = GetOption("predy_positive_class_threshold")
  ) |>
    transmute(
      TARGET_REAL = factor(ifelse(holdout$TARGET == 1L, "Sim", "Nao"), levels = c("Sim", "Nao")),
      TARGET_PRED = .pred_class,
      TARGET_PROB = .pred_positive
    ) |>
    EvaluateModelBinary(
      truth = TARGET_REAL,
      estimate = TARGET_PRED,
      TARGET_PROB,
      event_level = "first"
    ) |>
    transmute(
      METRIC = .metric,
      ESTIMATE = .estimate
    )

  ## Retorno
  # Retorna as metricas
  return(performanceResult)
}
####
## Fim
#
