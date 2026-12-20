#' @title Recuperar a Grade Inicial do Hyperparameter Tuning
#'
#' @usage
#' TuneModelInitialGrid(
#'   targetModel,
#'   dataReferencia,
#'   predictionHorizon,
#'   summaryWindow,
#'   landmarkWindow
#' )
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Lê os candidatos avaliados no tuning do mesmo contexto de modelo no mês anterior e
#' os devolve, nas escalas da busca, como grade inicial da Bayesian optimization
#' (`init_grid_dt`).
#'
#' @details
#' O contexto é o mesmo `TARGET_MODEL`, `PREDICTION_HORIZON`, `SUMMARY_WINDOW` e
#' `LANDMARK_WINDOW`, com `DATA_REFERENCIA` igual ao mês anterior ao da execução. Só os
#' 10 candidatos de maior `SCORE` entram na grade, para que ela não cresça a cada mês. A
#' consulta usa a view `dk.VW_ML_MODEL_ARTIFACT_TUNE_MODEL_XGBOOST_BINARY_LOGISTIC`, que
#' expõe em colunas os candidatos gravados no artefato
#' `TUNE_MODEL_XGBOOST_BINARY_LOGISTIC`.
#'
#' Os candidatos são convertidos para as escalas de `TuneModelBoundsXGBoost()`
#' (\eqn{u_1 = \log_{10}\eta}, \eqn{u_2 = \log_2 w}, \eqn{u_3 = \log(1 + \gamma)},
#' \eqn{u_4 = \log_2\lambda}). O escore observado no mês anterior não é repassado:
#' sem a coluna `Value`, `BayesianOptimization()` avalia cada candidato herdado nos folds
#' do mês corrente, e os escores de meses diferentes não se misturam. Os pontos fora dos
#' limites atuais são descartados.
#'
#' Encadeamento mensal: a execução de cada mês herda a busca do mês anterior. Com grade
#' inicial, `TuneModel()` dispensa pontos aleatórios e concentra o orçamento em
#' iterações guiadas; sem histórico (primeira execução do contexto), devolve `NULL`.
#'
#' ```{mermaid}
#' flowchart LR
#'   A["M-1: TUNE_MODEL (candidates)"] --> V[(VW_..._TUNE_MODEL_...)]
#'   V --> G["init_grid_dt de M"]
#'   G --> B[BayesianOptimization M]
#'   B --> C["M: TUNE_MODEL (candidates)"]
#'   C -.-> D["init_grid_dt de M+1"]
#' ```
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto como ponto de extensão e implementada
#' na versão 0.2.0, em estágio homologado.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(TuneModelInitialGrid, prefix = "##", code = FALSE, narrow = TRUE),
#'   "TuneModelInitialGrid_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(TuneModelInitialGrid, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "TuneModelInitialGrid_dependencias")`
#'
#' @param targetModel Nome do target, em maiúsculas.
#' @param dataReferencia Data de referência da execução.
#' @param predictionHorizon Inteiro com o horizonte preditivo, em meses.
#' @param summaryWindow Inteiro com a summary window, em meses.
#' @param landmarkWindow Inteiro com a landmark window, em meses.
#'
#' @returns Data frame com as colunas de `TuneModelBoundsXGBoost()`, ou `NULL`
#'   quando não há histórico.
#'
#' @family Hyperparameter Tuning
#'
#' @seealso \code{\link{TuneModel}}, \code{\link{ConvertTuneHistoryXGBoost}},
#'   \code{\link{DeleteModelRun}}
#'
#' @references
#' Feurer, M., Springenberg, J. T., & Hutter, F. (2015). Initializing Bayesian
#' Hyperparameter Optimization via Meta-Learning. Proceedings of AAAI 2015.
#' \url{https://doi.org/10.1609/aaai.v29i1.9354}
#'
#' @examples
#' \dontrun{
#' TuneModelInitialGrid("OF_INFLOW_AUTHORISED", as.Date("2026-10-01"), 3L, 6L, 36L)
#' }
#'
#' @importFrom DBI dbGetQuery
#' @importFrom lubridate floor_date %m-%
#'
#' @export
TuneModelInitialGrid <- function(
    targetModel,
    dataReferencia,
    predictionHorizon,
    summaryWindow,
    landmarkWindow
){
  ## Candidatos do mes anterior
  # Mesmo contexto de modelo, so os 10 melhores: a grade nao cresce mes a mes;
  # LAMBDA e palavra reservada no DuckDB 2.0 e vai entre aspas
  dataAnterior <- lubridate::floor_date(as.Date(dataReferencia), unit = "month") %m-% months(1L)
  candidatos <- DBI::dbGetQuery(
    conn = DuckdbConnection(),
    statement = DuckdbBindParams("
      SELECT
        COLSAMPLE_BYTREE AS colsample_bytree,
        log10(ETA) AS learning_rate_log10,
        MAX_DEPTH AS max_depth,
        log2(MIN_CHILD_WEIGHT) AS min_child_weight_log2,
        ln(1 + GAMMA) AS min_split_loss_log1p,
        SUBSAMPLE AS subsample,
        log2(\"LAMBDA\") AS reg_lambda_log2
      FROM dk.VW_ML_MODEL_ARTIFACT_TUNE_MODEL_XGBOOST_BINARY_LOGISTIC
      WHERE TARGET_MODEL = ? AND PREDICTION_HORIZON = ? AND SUMMARY_WINDOW = ?
        AND LANDMARK_WINDOW = ? AND DATA_REFERENCIA = ?
      ORDER BY SCORE DESC
      LIMIT 10
    ", list(toupper(targetModel), as.integer(predictionHorizon), as.integer(summaryWindow), as.integer(landmarkWindow), dataAnterior))
  )
  # Sem historico de tuning para o contexto, nao ha grade inicial
  if(nrow(candidatos) == 0L){
    return(NULL)
  }

  ## Candidatos dentro dos limites atuais
  # Descarta pontos fora do espaco de busca
  limites <- TuneModelBoundsXGBoost()
  dentro <- Reduce(
    f = `&`,
    x = lapply(names(limites), function(parametro){
      candidatos[[parametro]] >= min(limites[[parametro]]) & candidatos[[parametro]] <= max(limites[[parametro]])
    }),
    init = rep(TRUE, nrow(candidatos))
  )
  # Mantem os candidatos dentro dos limites atuais; sem candidatos validos, nao ha grade
  candidatos <- candidatos[dentro, names(limites), drop = FALSE]
  if(nrow(candidatos) == 0L){
    return(NULL)
  }

  ## Retorno
  # Retorna a grade inicial
  return(candidatos)
}
####
## Fim
#
