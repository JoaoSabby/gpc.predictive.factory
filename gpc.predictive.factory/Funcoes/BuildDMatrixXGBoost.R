#' @title Construir a Matriz XGBoost a partir da Matriz do Modelo
#'
#' @usage
#' BuildDMatrixXGBoost(
#'   modelMatrix,
#'   balancear = FALSE,
#'   pesoPositivo = 10L,
#'   nThreads = GetOption("predy_threads_limit")
#' )
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Converte a lista devolvida por `FetchModelMatrix()` em `xgboost::xgb.DMatrix`, com
#' rótulo, e, quando solicitado, aplica o imbalanced data treatment e os pesos de
#' classe.
#'
#' @details
#' Com `balancear = TRUE`, as etapas são:
#'
#' 1. monta um data frame com as features e `TARGET` como fator de níveis
#'     `c("Sim", "Nao")`, formato esperado por `BalanceClass()`;
#' 1. aplica `BalanceClass()` com a configuração da opção `predy_balance_class`;
#' 1. atribui peso \eqn{w_i} = `pesoPositivo` aos positivos e 1 aos negativos.
#'
#' O balanceamento é aplicado somente à porção de ajuste (`TRAIN` de cada fold e do
#' modelo final); as porções de early stopping (`VALID`), de avaliação dos folds e de
#' holdout (`TEST`) mantêm a distribuição original, o que preserva a estimativa de
#' desempenho.
#'
#' Sem `TARGET` (predição), a matriz é criada sem rótulo.
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.2.0 do projeto, em estágio homologado.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(BuildDMatrixXGBoost, prefix = "##", code = FALSE, narrow = TRUE),
#'   "BuildDMatrixXGBoost_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(BuildDMatrixXGBoost, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "BuildDMatrixXGBoost_dependencias")`
#'
#' @param modelMatrix Lista devolvida por `FetchModelMatrix()`.
#' @param balancear Lógico: aplica `BalanceClass()` e pesos (padrão: `FALSE`).
#' @param pesoPositivo Peso dos positivos quando `balancear = TRUE` (padrão: `10L`).
#' @param nThreads Inteiro com o número de threads (padrão: opção
#'   `predy_threads_limit`).
#'
#' @returns Objeto `xgb.DMatrix`.
#'
#' @family Modelagem
#'
#' @seealso \code{\link{FetchModelMatrix}}, \code{\link{BalanceClass}},
#'   \code{\link[xgboost]{xgb.DMatrix}}
#'
#' @references
#' Chen, T., & Guestrin, C. (2016). XGBoost: A Scalable Tree Boosting System.
#' Proceedings of the 22nd ACM SIGKDD, 785-794.
#' \url{https://doi.org/10.1145/2939672.2939785}
#'
#' He, H., & Garcia, E. A. (2009). Learning from Imbalanced Data. IEEE Transactions on
#' Knowledge and Data Engineering, 21(9), 1263-1284.
#' \url{https://doi.org/10.1109/TKDE.2008.239}
#'
#' @examples
#' \dontrun{
#' dTrain <- BuildDMatrixXGBoost(FetchModelMatrix("SPLIT_SET", sql, "SPLIT_ROLE = 'TRAIN'"), balancear = TRUE)
#' }
#'
#' @importFrom xgboost xgb.DMatrix
#'
#' @export
BuildDMatrixXGBoost <- function(
    modelMatrix,
    balancear = FALSE,
    pesoPositivo = 10L,
    nThreads = GetOption("predy_threads_limit")
){
  ## Predicao sem rotulo
  # Matriz apenas com as features
  if(is.null(modelMatrix$TARGET)){
    return(xgboost::xgb.DMatrix(
      data = as.matrix(modelMatrix$features),
      silent = TRUE,
      nthread = nThreads
    ))
  }

  ## Conjunto com o TARGET como fator
  # Formato esperado por BalanceClass
  nomesFeatures <- colnames(modelMatrix$features)
  conjunto <- modelMatrix$features
  conjunto$TARGET <- factor(ifelse(modelMatrix$TARGET == 1L, "Sim", "Nao"), levels = c("Sim", "Nao"))
  pesos <- NULL

  ## Imbalanced data treatment
  # Balanceamento e pesos de classe na porcao de ajuste
  if(isTRUE(balancear)){
    conjunto <- BalanceClass(
      database = conjunto,
      balanceClassConfig = GetOption("predy_balance_class"),
      nThreads = nThreads
    )
    pesos <- ifelse(conjunto$TARGET == "Sim", pesoPositivo, 1L)
  }

  ## Matriz XGBoost
  # Features, rotulo e pesos
  matrizXGBoost <- xgboost::xgb.DMatrix(
    data = as.matrix(conjunto[, nomesFeatures, drop = FALSE]),
    label = as.integer(conjunto$TARGET == "Sim"),
    weight = pesos,
    silent = TRUE,
    nthread = nThreads
  )

  ## Retorno
  # Retorna a matriz
  return(matrizXGBoost)
}
####
## Fim
#
