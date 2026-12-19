#' @title Avaliar um Candidato de Hiperparâmetros em um Fold
#'
#' @usage
#' TuneModelEvaluateXGBoostFold(fold, params)
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Carrega as três matrizes do fold e devolve a AUC-PR do candidato de hiperparâmetros
#' na porção de avaliação, por `TuneModelEvaluateXGBoost()`.
#'
#' @details
#' É a função aplicada a cada fold por `TuneModelEvaluateXGBoostFolds()` nos workers do
#' plano `future` (`furrr::future_map()`). As matrizes são lidas dos arquivos gravados
#' por `TuneModelFoldDataXGBoost()`, com `params$innerThreads` threads.
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.2.0 do projeto, extraída de
#' `TuneModelEvaluateXGBoostFolds()`, em estágio homologado.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(TuneModelEvaluateXGBoostFold, prefix = "##", code = FALSE, narrow = TRUE),
#'   "TuneModelEvaluateXGBoostFold_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(TuneModelEvaluateXGBoostFold, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "TuneModelEvaluateXGBoostFold_dependencias")`
#'
#' @param fold Inteiro com o número do fold.
#' @param params Lista com os hiperparâmetros do candidato, `splits` e `innerThreads`.
#'
#' @returns Número com a AUC-PR do fold.
#'
#' @family Hyperparameter Tuning
#'
#' @seealso \code{\link{TuneModelEvaluateXGBoostFolds}},
#'   \code{\link{TuneModelEvaluateXGBoost}}
#'
#' @references
#' Davis, J., & Goadrich, M. (2006). The relationship between Precision-Recall and ROC
#' curves. Proceedings of ICML 2006, 233-240.
#' \url{https://doi.org/10.1145/1143844.1143874}
#'
#' @examples
#' \dontrun{
#' TuneModelEvaluateXGBoostFold(1L, params)
#' }
#'
#' @importFrom xgboost xgb.DMatrix
#'
#' @export
TuneModelEvaluateXGBoostFold <- function(fold, params){
  ## Avaliacao do candidato no fold
  # Le as matrizes e calcula a AUC-PR
  desempenho <- TuneModelEvaluateXGBoost(
    xgbTuneSetTrain = xgboost::xgb.DMatrix(data = params$splits[[fold]]$Train, silent = TRUE, nthread = params$innerThreads),
    xgbTuneSetValid = xgboost::xgb.DMatrix(data = params$splits[[fold]]$Valid, silent = TRUE, nthread = params$innerThreads),
    xgbTuneSetTest  = xgboost::xgb.DMatrix(data = params$splits[[fold]]$Test, silent = TRUE, nthread = params$innerThreads),
    params = params
  )

  ## Retorno
  # Retorna a AUC-PR do fold
  return(desempenho)
}
####
## Fim
#
