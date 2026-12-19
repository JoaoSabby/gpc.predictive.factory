#' @title Ajustar o Modelo Final com XGBoost
#'
#' @usage
#' FitModelXGBoost(splitSet, selectFeaturesFilter, hyperParams)
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Ajusta o modelo XGBoost binário final com os hiperparâmetros otimizados, grava o
#' modelo em JSON compactado em `.zip` na pasta de artefatos e devolve o caminho do
#' arquivo.
#'
#' @details
#' As etapas são:
#'
#' 1. matrizes de ajuste (`TRAIN`, balanceada e ponderada) e de early stopping
#'     (`VALID`) por `FitModelDataXGBoost()`;
#' 1. treino por `xgb.train()` com até 6.000 rodadas e `early_stopping_rounds = 50`,
#'     árvores `gbtree`, método `hist`, `max_bin = 1024`, objetivo `binary:logistic` e
#'     métrica `aucpr` na porção `VALID`;
#' 1. gravação do modelo em JSON por `xgb.save.raw()`, compactação em
#'     `predictive_model.zip` e remoção do JSON temporário.
#'
#' A função de perda ponderada minimizada é
#' \deqn{\mathcal{L} = \sum_i w_i \, \ell(y_i, \hat{y}_i) + \sum_k \Omega(f_k)}
#' com \eqn{w_i = 10} quando \eqn{y_i = 1} e \eqn{w_i = 1} quando \eqn{y_i = 0}.
#'
#' Os hiperparâmetros são lidos de `hyperParams$results`, na escala do XGBoost. A
#' semente do XGBoost é `42`.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(FitModelXGBoost, prefix = "##", code = FALSE,
#'   narrow = TRUE), "FitModelXGBoost_fluxo")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto e revista na versão 0.2.0 (matrizes de
#' `im.SPLIT_SET`, early stopping e leitura correta de `results`), em estágio
#' homologado.
#'
#' @section Efeitos Colaterais:
#' - grava `predictive_model.zip` na pasta de artefatos do modelo.
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(FitModelXGBoost, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "FitModelXGBoost_dependencias")`
#'
#' @param splitSet Nome da tabela em `im` devolvido por `ResampleDataModel()`.
#' @param selectFeaturesFilter Lista devolvida por `SelectFeatures()`.
#' @param hyperParams Lista devolvida por `TuneModel()`.
#'
#' @returns Vetor de caracteres com o caminho de `predictive_model.zip`.
#'
#' @family Modelagem
#'
#' @seealso \code{\link{FitModel}}, \code{\link{FitModelDataXGBoost}},
#'   \code{\link{TuneModel}}
#'
#' @references
#' Chen, T., & Guestrin, C. (2016). XGBoost: A Scalable Tree Boosting System.
#' Proceedings of the 22nd ACM SIGKDD, 785-794.
#' \url{https://doi.org/10.1145/2939672.2939785}
#'
#' @examples
#' \dontrun{
#' fileModel <- FitModelXGBoost("SPLIT_SET", selectFeaturesFilter, hyperParams)
#' }
#'
#' @importFrom glue glue
#' @importFrom xgboost xgb.params xgb.save.raw xgb.train
#' @importFrom zip zipr
#'
#' @export
FitModelXGBoost <- function(splitSet, selectFeaturesFilter, hyperParams){
  ## Matrizes do modelo final
  # Ajuste e early stopping
  matrizes <- FitModelDataXGBoost(
    splitSet = splitSet,
    selectFeaturesFilter = selectFeaturesFilter
  )

  ## Treino
  # Hiperparametros otimizados na escala do XGBoost
  set.seed(42L)
  fittedModel <- xgboost::xgb.train(
    data                  = matrizes$train,
    evals                 = list(validation = matrizes$valid),
    nrounds               = 6000L,
    early_stopping_rounds = 50L,
    verbose               = 0L,
    maximize              = TRUE,
    params = xgboost::xgb.params(
      booster             = "gbtree",
      objective           = "binary:logistic",
      eval_metric         = "aucpr",
      grow_policy         = "depthwise",
      device              = "cpu",
      tree_method         = "hist",
      sampling_method     = "uniform",
      max_bin             = 1024L,
      verbosity           = 0L,
      seed                = 42L,
      colsample_bytree    = hyperParams$results$colsample_bytree,
      learning_rate       = hyperParams$results$learning_rate,
      max_delta_step      = hyperParams$results$max_delta_step,
      max_depth           = hyperParams$results$max_depth,
      min_child_weight    = hyperParams$results$min_child_weight,
      min_split_loss      = hyperParams$results$min_split_loss,
      reg_alpha           = hyperParams$results$reg_alpha,
      reg_lambda          = hyperParams$results$reg_lambda,
      subsample           = hyperParams$results$subsample,
      nthread             = GetOption("predy_threads_limit")
    )
  )

  ## Gravacao do modelo
  # JSON universal compactado
  jsonFile <- glue::glue("{tempdir()}/predictive_model_{modelRunConfig$idModel}.json")
  writeBin(con = jsonFile, object = xgboost::xgb.save.raw(model = fittedModel, raw_format = "json"))
  fileModel <- file.path(modelRunConfig$paths$artifactsPath, "predictive_model.zip")
  zip::zipr(zipfile = fileModel, files = jsonFile, compression_level = 9L)
  file.remove(jsonFile)

  ## Retorno
  # Retorna o caminho do arquivo
  return(fileModel)
}
####
## Fim
#
