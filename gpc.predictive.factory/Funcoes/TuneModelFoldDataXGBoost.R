#' @title Preparar as Matrizes XGBoost de um Fold do Tuning
#'
#' @usage
#' TuneModelFoldDataXGBoost(
#'   fold,
#'   splitSet,
#'   selectFeaturesFilter,
#'   dirDMatrix,
#'   nThreads
#' )
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Lê de `im.SPLIT_SET` as três porções de um fold da validação cruzada, aplica a
#' projeção do filtro de features, balanceia a porção de ajuste e grava as três
#' matrizes `xgb.DMatrix` em arquivos binários.
#'
#' @details
#' Para o fold \eqn{j}:
#'
#' | Porção | Condição em `im.SPLIT_SET` | Tratamento | Arquivo |
#' |---|---|---|---|
#' | ajuste | `SPLIT_ROLE = 'TRAIN' AND FOLD_ID <> j` | `BalanceClass()` e pesos | `xgb_dmatrix_fold_j_train.data` |
#' | early stopping | `SPLIT_ROLE = 'VALID' AND FOLD_ID <> j` | nenhum | `xgb_dmatrix_fold_j_valid.data` |
#' | avaliação | `SPLIT_ROLE <> 'TEST' AND FOLD_ID = j` | nenhum | `xgb_dmatrix_fold_j_test.data` |
#'
#' As matrizes são gravadas uma vez, antes da Bayesian optimization, e relidas a cada
#' avaliação de candidato por `TuneModelEvaluateXGBoostFold()`, o que evita repetir a
#' leitura e o balanceamento.
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto e revista na versão 0.2.0 (leitura do
#' fold em SQL a partir de `FOLD_ID`), em estágio homologado.
#'
#' @section Efeitos Colaterais:
#' - grava três arquivos binários em `dirDMatrix`.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(TuneModelFoldDataXGBoost, prefix = "##", code = FALSE, narrow = TRUE),
#'   "TuneModelFoldDataXGBoost_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(TuneModelFoldDataXGBoost, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "TuneModelFoldDataXGBoost_dependencias")`
#'
#' @param fold Inteiro com o número do fold.
#' @param splitSet Nome da tabela em `im` devolvido por `ResampleDataModel()`.
#' @param selectFeaturesFilter Lista devolvida por `SelectFeatures()`.
#' @param dirDMatrix Pasta dos arquivos das matrizes.
#' @param nThreads Inteiro com o número de threads.
#'
#' @returns Lista com os caminhos `Train`, `Valid` e `Test`.
#'
#' @family Hyperparameter Tuning
#'
#' @seealso \code{\link{TuneModelResampleFoldsXGBoost}}, \code{\link{FetchModelMatrix}},
#'   \code{\link{BuildDMatrixXGBoost}}
#'
#' @references
#' XGBoost. DMatrix binary format.
#' \url{https://xgboost.readthedocs.io/en/stable/R-package/index.html}
#'
#' @examples
#' \dontrun{
#' TuneModelFoldDataXGBoost(1L, "SPLIT_SET", selectFeaturesFilter, tempdir(), 4L)
#' }
#'
#' @importFrom glue glue
#' @importFrom purrr walk
#' @importFrom xgboost xgb.DMatrix.save
#'
#' @export
TuneModelFoldDataXGBoost <- function(
    fold,
    splitSet,
    selectFeaturesFilter,
    dirDMatrix,
    nThreads
){
  ## Arquivos do fold
  # Caminhos das tres matrizes
  arquivos <- list(
    Train = file.path(dirDMatrix, paste0("xgb_dmatrix_fold_", fold, "_train.data")),
    Valid = file.path(dirDMatrix, paste0("xgb_dmatrix_fold_", fold, "_valid.data")),
    Test  = file.path(dirDMatrix, paste0("xgb_dmatrix_fold_", fold, "_test.data"))
  )
  # Condicoes de cada porcao
  condicoes <- list(
    Train = glue::glue("SPLIT_ROLE = 'TRAIN' AND FOLD_ID <> {as.integer(fold)}"),
    Valid = glue::glue("SPLIT_ROLE = 'VALID' AND FOLD_ID <> {as.integer(fold)}"),
    Test  = glue::glue("SPLIT_ROLE <> 'TEST' AND FOLD_ID = {as.integer(fold)}")
  )

  ## Gravacao das matrizes
  # Balanceamento apenas na porcao de ajuste
  purrr::walk(names(arquivos), function(parte){
    xgboost::xgb.DMatrix.save(
      dmatrix = BuildDMatrixXGBoost(
        modelMatrix = FetchModelMatrix(
          tabela = splitSet,
          projectionSql = selectFeaturesFilter$projection_sql,
          condicao = condicoes[[parte]]
        ),
        balancear = (parte == "Train"),
        nThreads = nThreads
      ),
      fname = arquivos[[parte]]
    )
  })

  ## Retorno
  # Retorna os caminhos
  return(arquivos)
}
####
## Fim
#
