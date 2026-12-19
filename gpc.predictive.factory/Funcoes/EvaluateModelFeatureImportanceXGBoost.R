#' @title Calcular a Importância das Features do Modelo XGBoost
#'
#' @usage
#' EvaluateModelFeatureImportanceXGBoost(fileModel)
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Calcula a importância de cada feature do modelo final pelas três medidas do XGBoost
#' (gain, cover e frequency) e devolve o conteúdo do artefato
#' `EVALUATE_MODEL_FEATURE_IMPORTANCE_XGBOOST`.
#'
#' @details
#' A importância é lida das árvores do booster por `xgboost::xgb.importance()`:
#'
#' | Medida | Significado |
#' |---|---|
#' | `gain` | Contribuição média da feature para a redução da perda nas divisões em que aparece |
#' | `cover` | Proporção média de observações afetadas pelas divisões da feature |
#' | `frequency` | Proporção de divisões, entre todas as árvores, que usam a feature |
#'
#' As três medidas somam 1 sobre as features usadas pelo modelo; features que não aparecem
#' em nenhuma divisão não constam do resultado. O resultado é ordenado pelo `gain`, em
#' ordem decrescente, e alimenta o model card (`PublishVetiverModelCard()`).
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(EvaluateModelFeatureImportanceXGBoost, prefix = "##",
#'   code = FALSE, narrow = TRUE), "EvaluateModelFeatureImportanceXGBoost_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(EvaluateModelFeatureImportanceXGBoost, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "EvaluateModelFeatureImportanceXGBoost_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.2.0 do projeto, em estágio homologado.
#'
#' @param fileModel Caminho do arquivo do modelo, devolvido por `FitModel()`.
#'
#' @returns Data frame com as colunas `feature`, `gain`, `cover` e `frequency`, uma linha
#'   por feature usada pelo modelo.
#'
#' @family Modelagem
#'
#' @seealso \code{\link{EvaluateModel}}, \code{\link{LoadModelXGBoost}},
#'   \code{\link{Publish_ML_MODEL_ARTIFACT}}, \code{\link{PublishVetiverModelCard}}
#'
#' @references
#' Chen, T.; Guestrin, C. (2016). XGBoost: A Scalable Tree Boosting System. Proceedings
#' of the 22nd ACM SIGKDD International Conference on Knowledge Discovery and Data Mining,
#' 785-794. \url{https://doi.org/10.1145/2939672.2939785}
#'
#' XGBoost. Feature Importance (`xgb.importance`).
#' \url{https://xgboost.readthedocs.io/en/stable/R-package/}
#'
#' @examples
#' \dontrun{
#' featureImportance <- EvaluateModelFeatureImportanceXGBoost(fileModel = fileModel)
#' }
#'
#' @importFrom xgboost xgb.importance
#'
#' @export
EvaluateModelFeatureImportanceXGBoost <- function(fileModel){
  ## Modelo
  # Carrega o booster gravado por FitModel()
  fittedModel <- LoadModelXGBoost(fileModel)

  ## Importancia
  # Gain, cover e frequency de cada feature usada nas arvores
  importancia <- as.data.frame(xgboost::xgb.importance(model = fittedModel))

  ## Conteudo do artefato
  # Nomes em minusculas, conforme o contrato, e ordem decrescente de gain
  importancia <- data.frame(
    feature = importancia$Feature,
    gain = importancia$Gain,
    cover = importancia$Cover,
    frequency = importancia$Frequency
  )
  # Ordena as features pelo ganho, em ordem decrescente, e renumera as linhas
  importancia <- importancia[order(-importancia$gain), , drop = FALSE]
  rownames(importancia) <- NULL

  ## Retorno
  # Retorna a importancia das features
  return(importancia)
}
####
## Fim
#
