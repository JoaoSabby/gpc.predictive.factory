#' @title Converter o Histórico da Busca Bayesiana para o Contrato de Tuning
#'
#' @usage
#' ConvertTuneHistoryXGBoost(history, params, nrounds = 2000L)
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Converte o histórico de `rBayesianOptimization::BayesianOptimization()`, expresso nas
#' escalas transformadas da busca, em candidatos com os nomes e as escalas nativas do
#' XGBoost, no formato do artefato `TUNE_MODEL_XGBOOST_BINARY_LOGISTIC`.
#'
#' @details
#' | Coluna do histórico | Campo do contrato | Conversão |
#' |---|---|---|
#' | `Round` | `candidate_id` | |
#' | `learning_rate_log10` | `eta` | \eqn{10^u} |
#' | `max_depth` | `max_depth` | arredondamento |
#' | `min_child_weight_log2` | `min_child_weight` | \eqn{2^u} |
#' | `subsample` | `subsample` | |
#' | `colsample_bytree` | `colsample_bytree` | |
#' | `min_split_loss_log1p` | `gamma` | \eqn{e^u - 1} |
#' | `reg_lambda_log2` | `lambda` | \eqn{2^u} |
#' | `Value` | `score` | AUC-PR média dos folds |
#'
#' `alpha` e `max_delta_step` são os valores fixos de `params`; `scale_pos_weight` é 1,
#' pois o peso dos positivos é aplicado por observação (`BuildDMatrixXGBoost()`);
#' `nrounds` é o limite de rodadas do tuning, com early stopping.
#'
#' O histórico convertido alimenta a view
#' `VW_ML_MODEL_ARTIFACT_TUNE_MODEL_XGBOOST_BINARY_LOGISTIC`, lida por
#' `TuneModelInitialGrid()` nas execuções seguintes.
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.2.0 do projeto, em estágio homologado.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(ConvertTuneHistoryXGBoost, prefix = "##", code = FALSE, narrow = TRUE),
#'   "ConvertTuneHistoryXGBoost_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(ConvertTuneHistoryXGBoost, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "ConvertTuneHistoryXGBoost_dependencias")`
#'
#' @param history Data frame `History` devolvido por `BayesianOptimization()`.
#' @param params Lista de parâmetros de `TuneModel()`, com `reg_alpha` e
#'   `max_delta_step`.
#' @param nrounds Inteiro com o limite de rodadas do tuning (padrão: `2000L`).
#'
#' @returns Data frame com um candidato por linha, nos campos do contrato.
#'
#' @family Hyperparameter Tuning
#'
#' @seealso \code{\link{TuneModel}}, \code{\link{TuneModelInitialGrid}}
#'
#' @references
#' XGBoost Parameters.
#' \url{https://xgboost.readthedocs.io/en/stable/parameter.html}
#'
#' @examples
#' \dontrun{
#' ConvertTuneHistoryXGBoost(hyperParams$History, params)
#' }
#'
#' @export
ConvertTuneHistoryXGBoost <- function(history, params, nrounds = 2000L){
  ## Conversao vetorizada
  # Um candidato por linha, na escala do XGBoost
  candidatos <- tibble::tibble(
    candidate_id = as.integer(history$Round),
    objective = "binary:logistic",
    eta = 10^history$learning_rate_log10,
    max_depth = as.integer(round(history$max_depth)),
    min_child_weight = 2^history$min_child_weight_log2,
    subsample = history$subsample,
    colsample_bytree = history$colsample_bytree,
    gamma = expm1(history$min_split_loss_log1p),
    lambda = 2^history$reg_lambda_log2,
    alpha = as.double(params$reg_alpha),
    max_delta_step = as.double(params$max_delta_step),
    scale_pos_weight = 1,
    nrounds = as.integer(nrounds),
    score = history$Value
  )

  ## Retorno
  # Retorna os candidatos
  return(candidatos)
}
####
## Fim
#
