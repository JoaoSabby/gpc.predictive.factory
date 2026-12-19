#' @title Preparar os Folds do Hyperparameter Tuning
#'
#' @usage
#' TuneModelResampleFoldsXGBoost(splitSet, selectFeaturesFilter, params)
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Cria a pasta temporária das matrizes e prepara, para cada fold de `im.SPLIT_SET`, as
#' matrizes de ajuste, early stopping e avaliação.
#'
#' @details
#' Os folds já estão definidos em `FOLD_ID` por `ResampleDataModel()`; esta função não
#' sorteia nada. Cada fold é preparado por `TuneModelFoldDataXGBoost()`, em
#' sequência, pois a leitura do DuckDB já é paralela e o custo dominante do tuning está
#' no treino do XGBoost.
#'
#' A pasta é `<tempdir()>/<idModel>`, recriada a cada execução.
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto e revista na versão 0.2.0 (folds lidos
#' de `FOLD_ID`), em estágio homologado.
#'
#' @section Efeitos Colaterais:
#' - recria a pasta das matrizes e grava três arquivos por fold.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(TuneModelResampleFoldsXGBoost, prefix = "##", code = FALSE, narrow = TRUE),
#'   "TuneModelResampleFoldsXGBoost_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(TuneModelResampleFoldsXGBoost, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "TuneModelResampleFoldsXGBoost_dependencias")`
#'
#' @param splitSet Nome da tabela em `im` devolvido por `ResampleDataModel()`.
#' @param selectFeaturesFilter Lista devolvida por `SelectFeatures()`.
#' @param params Lista de parâmetros montada por `TuneModel()`, com `nFolds` e
#'   `innerThreads`.
#'
#' @returns Lista com um elemento por fold, cada um com os caminhos `Train`, `Valid` e
#'   `Test`.
#'
#' @family Hyperparameter Tuning
#'
#' @seealso \code{\link{TuneModel}}, \code{\link{TuneModelFoldDataXGBoost}}
#'
#' @references
#' Kohavi, R. (1995). A study of cross-validation and bootstrap for accuracy estimation
#' and model selection. Proceedings of IJCAI 1995, 1137-1143.
#'
#' @examples
#' \dontrun{
#' params$splits <- TuneModelResampleFoldsXGBoost("SPLIT_SET", selectFeaturesFilter, params)
#' }
#'
#' @export
TuneModelResampleFoldsXGBoost <- function(splitSet, selectFeaturesFilter, params){
  ## Pasta das matrizes
  # Recria a pasta do modelo
  dirDMatrix <- file.path(tempdir(), getOption("idModel"))
  unlink(dirDMatrix, force = TRUE, recursive = TRUE)
  dir.create(path = dirDMatrix, showWarnings = FALSE, recursive = TRUE, mode = "0775")

  ## Preparacao dos folds
  # Tres matrizes por fold
  foldsFilesDMatrix <- lapply(
    X = seq_len(params$nFolds),
    FUN = TuneModelFoldDataXGBoost,
    splitSet = splitSet,
    selectFeaturesFilter = selectFeaturesFilter,
    dirDMatrix = dirDMatrix,
    nThreads = params$threads_limit
  )

  ## Retorno
  # Retorna os caminhos por fold
  return(foldsFilesDMatrix)
}
####
## Fim
#
