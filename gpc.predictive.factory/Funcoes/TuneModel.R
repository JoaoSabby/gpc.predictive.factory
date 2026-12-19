#' @title Otimizar os Hiperparâmetros do Modelo Binário por Busca Bayesiana
#'
#' @usage
#' TuneModel(splitSet, selectFeaturesFilter)
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Executa a Bayesian optimization dos hiperparâmetros do XGBoost, avaliando cada
#' candidato pela média da AUC-PR nos folds de `im.SPLIT_SET`, e devolve o melhor
#' conjunto na escala do XGBoost e o histórico de candidatos no formato do artefato
#' `TUNE_MODEL_XGBOOST_BINARY_LOGISTIC`.
#'
#' @details
#' As etapas são:
#'
#' 1. montagem de `params`: motor, limites de threads, número de folds, contagens de
#'     classe (consultadas em SQL) e hiperparâmetros fixos de
#'     `predy_engine_model_xgboost`;
#' 1. grade inicial por `TuneModelInitialGrid()`, a partir do tuning do mesmo contexto no
#'     mês anterior;
#' 1. criação de um cluster aninhado por `CreateNestedCluster()`, com
#'     `predy_tune_threads_outer` workers externos, registrado como plano `future`;
#' 1. preparação das matrizes de cada fold por `TuneModelResampleFoldsXGBoost()`;
#' 1. registro de `params` na opção `predyTuneParams` e otimização por
#'     `rBayesianOptimization::BayesianOptimization()` com a função objetivo
#'     `TuneModelEvaluateFoldsAdapter()`, processo gaussiano de núcleo exponencial de
#'     potência 2 e aquisição por melhoria esperada (`acq = "ei"`, `eps = 0`);
#' 1. conversão do melhor ponto (`results`) e do histórico (`candidates`) para a escala
#'     do XGBoost.
#'
#' | Grade inicial | `init_points` | `n_iter` |
#' |---|---|---|
#' | ausente (primeira execução do contexto) | 2 | 1 |
#' | candidatos do mês anterior | 0 | 10 |
#'
#' A busca ocorre em escalas transformadas (`TuneModelBoundsXGBoost()`), revertidas por
#' \deqn{\eta = 10^{u_1}, \quad w = 2^{u_2}, \quad \gamma = e^{u_3} - 1, \quad \lambda = 2^{u_4}.}
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(TuneModel, prefix = "##", code = FALSE,
#'   narrow = TRUE), "TuneModel_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(TuneModel, max_depth = 2,
#'   show_imports = "packages", lines = FALSE), "TuneModel_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto e revista na versão 0.2.0 (folds de
#' `im.SPLIT_SET`, função objetivo em arquivo próprio, grade inicial encadeada e remoção
#' do motor LightGBM), em estágio homologado.
#'
#' @section Efeitos Colaterais:
#' - cria um cluster e altera o plano `future`; no `on.exit()`, restaura o plano
#'   sequencial, encerra o cluster e restaura a afinidade de CPU original;
#' - grava matrizes `xgb.DMatrix` em `tempdir()`;
#' - define as opções `predyTuneParams` e `tmpCount`;
#' - com depuração ativa, recria o arquivo de log de depuração;
#' - depende dos objetos globais `targetModel`, `dataReferencia`, `predictionHorizon`,
#'   `summaryWindow` e `landmarkWindow`.
#'
#' @section Complexidade Computacional:
#' Sendo \eqn{K} o número de folds, \eqn{I} o número de avaliações e \eqn{T} o custo de um
#' ajuste XGBoost com parada antecipada, o custo é \eqn{O(I \cdot K \cdot T)}, com os
#' \eqn{K} folds de cada avaliação executados em paralelo.
#'
#' @param splitSet Nome da tabela em `im` devolvido por `ResampleDataModel()`.
#' @param selectFeaturesFilter Lista devolvida por `SelectFeatures()`.
#'
#' @returns Lista retornada por `BayesianOptimization()` (`Best_Par`, `Best_Value`,
#'   `History` e `Pred`), acrescida de `results` (melhores hiperparâmetros na escala do
#'   XGBoost), `candidates` (data frame de candidatos no formato do contrato) e `best`
#'   (candidato de maior escore).
#'
#' @family Hyperparameter Tuning
#'
#' @seealso \code{\link{TuneModelResampleFoldsXGBoost}},
#'   \code{\link{TuneModelEvaluateFoldsAdapter}}, \code{\link{TuneModelInitialGrid}},
#'   \code{\link{ConvertTuneHistoryXGBoost}}, \code{\link{FitModelXGBoost}}
#'
#' @references
#' Jones, D. R., Schonlau, M., & Welch, W. J. (1998). Efficient global optimization of
#' expensive black-box functions. Journal of Global Optimization, 13(4), 455-492.
#' \url{https://doi.org/10.1023/A:1008306431147}
#'
#' Shahriari, B., Swersky, K., Wang, Z., Adams, R. P., & de Freitas, N. (2016). Taking the
#' human out of the loop: A review of Bayesian optimization. Proceedings of the IEEE,
#' 104(1), 148-175.
#' \url{https://doi.org/10.1109/JPROC.2015.2494218}
#'
#' rBayesianOptimization: Bayesian Optimization of Hyperparameters.
#' \url{https://cran.r-project.org/package=rBayesianOptimization}
#'
#' @examples
#' \dontrun{
#' hyperParams <- TuneModel(splitSet = "SPLIT_SET", selectFeaturesFilter = selectFeaturesFilter)
#' hyperParams$results
#' }
#'
#' @importFrom DBI dbGetQuery
#' @importFrom future cluster plan sequential
#' @importFrom glue glue
#' @importFrom logger appender_file log_appender log_threshold TRACE
#' @importFrom parallel mcaffinity stopCluster
#' @importFrom rBayesianOptimization BayesianOptimization
#'
#' @export
TuneModel <- function(splitSet, selectFeaturesFilter){
  ## Parametros da execucao
  # Motor, threads e folds
  params <- list()
  params$engine_model  <- GetOption("predy_engine_model")
  params$threads_limit <- GetOption("predy_threads_limit")
  params$nFolds        <- GetOption("predy_tune_num_folds")
  params$positiveClass <- "Sim"
  params$negativeClass <- "Nao"
  # Contagens de classe na porcao de treino
  contagens <- DBI::dbGetQuery(
    conn = DuckdbConnection(),
    statement = glue::glue("
      SELECT sum(TARGET) AS POSITIVOS, count(*) - sum(TARGET) AS NEGATIVOS
      FROM im.{splitSet} WHERE SPLIT_ROLE <> 'TEST'
    ")
  )
  # Contagens de classe e numero de features, usados nos limites e no peso das classes
  params$positiveCount <- as.integer(contagens$POSITIVOS)
  params$negativeCount <- as.integer(contagens$NEGATIVOS)
  params$nFeatures     <- as.integer(selectFeaturesFilter$feature_count)
  # Valida o algoritmo: somente o XGBoost esta implementado
  if(params$engine_model != "xgboost"){
    stop("Algoritmo preditivo (engine model) invalido: somente xgboost", call. = FALSE)
  }
  # Acrescenta os hiperparametros fixos definidos nas opcoes (predy_engine_model_xgboost)
  params <- c(params, GetOption("predy_engine_model_xgboost"))
  # Grade inicial a partir do tuning do mes anterior
  params$initialGrid <- TuneModelInitialGrid(
    targetModel = targetModel,
    dataReferencia = dataReferencia,
    predictionHorizon = predictionHorizon,
    summaryWindow = summaryWindow,
    landmarkWindow = landmarkWindow
  )

  ## Cluster aninhado para os folds
  # Workers externos e threads internas
  foldCluster <- CreateNestedCluster(
    outerWorkers = GetOption("predy_tune_threads_outer")
  )
  # Registra o cluster como plano future e garante, ao final, o retorno ao plano
  # sequencial, o encerramento do cluster e a afinidade original de CPUs
  plan(cluster, workers = foldCluster)
  on.exit({
    invisible(try(plan(sequential), silent = TRUE))
    invisible(try(parallel::stopCluster(foldCluster), silent = TRUE))
    invisible(try(parallel::mcaffinity(attr(foldCluster, "originalAffinity")), silent = TRUE))
  }, add = TRUE)
  # Threads do nivel interno, usadas pelo XGBoost em cada fold
  params$innerThreads <- attr(foldCluster, "innerThreads")

  ## Matrizes dos folds
  # Ajuste, early stopping e avaliacao de cada fold
  params$splits <- TuneModelResampleFoldsXGBoost(
    splitSet = splitSet,
    selectFeaturesFilter = selectFeaturesFilter,
    params = params
  )

  ## Registro de depuracao
  # Log por avaliacao no namespace debugger
  if(isTRUE(GetOption("predy_tune_debug"))){
    fileLog <- "/soft/bdq/log/ufrgs/gpc.predictive.factory/debugger.log"
    try(file.remove(fileLog), silent = TRUE)
    logger::log_appender(logger::appender_file(fileLog), namespace = "debugger")
    logger::log_threshold(logger::TRACE, namespace = "debugger")
  }

  ## Bayesian optimization
  # Parametros fixos lidos pela funcao objetivo
  options(predyTuneParams = params, tmpCount = 0L)
  nInitPoints <- if(is.null(params$initialGrid)) 2L else 0L
  nIter <- if(is.null(params$initialGrid)) 1L else 10L
  hyperParams <- suppressWarnings(
    rBayesianOptimization::BayesianOptimization(
      FUN = TuneModelEvaluateFoldsAdapter,
      bounds = TuneModelBoundsXGBoost(),
      init_grid_dt = params$initialGrid,
      init_points = nInitPoints,
      n_iter = nIter,
      acq = "ei",
      eps = 0.0,
      kernel = list(type = "exponential", power = 2L),
      verbose = TRUE
    )
  )

  ## Conversao para a escala do XGBoost
  # Melhor ponto
  hyperParams$results <- list(
    colsample_bytree = as.double(hyperParams$Best_Par["colsample_bytree"]),
    learning_rate    = as.double(10^hyperParams$Best_Par["learning_rate_log10"]),
    max_delta_step   = params$max_delta_step,
    max_depth        = as.integer(round(hyperParams$Best_Par["max_depth"], digits = 0L)),
    min_child_weight = as.double(2^hyperParams$Best_Par["min_child_weight_log2"]),
    min_split_loss   = as.double(expm1(hyperParams$Best_Par["min_split_loss_log1p"])),
    reg_alpha        = params$reg_alpha,
    reg_lambda       = as.double(2^hyperParams$Best_Par["reg_lambda_log2"]),
    subsample        = as.double(hyperParams$Best_Par["subsample"])
  )
  # Historico de candidatos no formato do contrato
  hyperParams$candidates <- ConvertTuneHistoryXGBoost(history = hyperParams$History, params = params)
  hyperParams$best <- hyperParams$candidates[which.max(hyperParams$candidates$score), , drop = FALSE]

  ## Retorno
  # Retorna o resultado da otimizacao
  return(hyperParams)
}
####
## Fim
#
