#' @title Preparar as Matrizes XGBoost do Modelo Final
#'
#' @usage
#' FitModelDataXGBoost(
#'   splitSet,
#'   selectFeaturesFilter,
#'   nThreads = GetOption("predy_threads_limit")
#' )
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Lê de `im.SPLIT_SET` as porções de ajuste (`TRAIN`) e de early stopping (`VALID`) de
#' todos os folds, aplica a projeção do filtro de features e devolve as duas matrizes
#' `xgb.DMatrix` do modelo final.
#'
#' @details
#' | Porção | Condição | Tratamento |
#' |---|---|---|
#' | ajuste | `SPLIT_ROLE = 'TRAIN'` | `BalanceClass()` e peso 10 nos positivos |
#' | early stopping | `SPLIT_ROLE = 'VALID'` | nenhum |
#'
#' A divisão é a mesma usada no tuning, agora sem excluir fold algum: o modelo final usa
#' 90% da base (holdout excluído), na proporção 80/20 entre ajuste e early stopping.
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto e revista na versão 0.2.0 (leitura de
#' `im.SPLIT_SET`), em estágio homologado.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(FitModelDataXGBoost, prefix = "##", code = FALSE, narrow = TRUE),
#'   "FitModelDataXGBoost_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(FitModelDataXGBoost, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "FitModelDataXGBoost_dependencias")`
#'
#' @param splitSet Nome da tabela em `im` devolvido por `ResampleDataModel()`.
#' @param selectFeaturesFilter Lista devolvida por `SelectFeatures()`.
#' @param nThreads Inteiro com o número de threads (padrão: opção
#'   `predy_threads_limit`).
#'
#' @returns Lista com `train` e `valid`, objetos `xgb.DMatrix` com rótulo.
#'
#' @family Modelagem
#'
#' @seealso \code{\link{FitModelXGBoost}}, \code{\link{BuildDMatrixXGBoost}}
#'
#' @references
#' Prechelt, L. (2012). Early Stopping: But When? In Neural Networks: Tricks of the
#' Trade (2nd ed., pp. 53-67). Springer.
#' \url{https://doi.org/10.1007/978-3-642-35289-8_5}
#'
#' @examples
#' \dontrun{
#' matrizes <- FitModelDataXGBoost("SPLIT_SET", selectFeaturesFilter)
#' }
#'
#' @export
FitModelDataXGBoost <- function(
    splitSet,
    selectFeaturesFilter,
    nThreads = GetOption("predy_threads_limit")
){
  ## Porcao de ajuste
  # Balanceada e com pesos
  xgbTrain <- BuildDMatrixXGBoost(
    modelMatrix = FetchModelMatrix(splitSet, selectFeaturesFilter$projection_sql, "SPLIT_ROLE = 'TRAIN'"),
    balancear = TRUE,
    nThreads = nThreads
  )

  ## Porcao de early stopping
  # Distribuicao original
  xgbValid <- BuildDMatrixXGBoost(
    modelMatrix = FetchModelMatrix(splitSet, selectFeaturesFilter$projection_sql, "SPLIT_ROLE = 'VALID'"),
    balancear = FALSE,
    nThreads = nThreads
  )

  ## Retorno
  # Retorna as matrizes do modelo final
  return(list(train = xgbTrain, valid = xgbValid))
}
####
## Fim
#
