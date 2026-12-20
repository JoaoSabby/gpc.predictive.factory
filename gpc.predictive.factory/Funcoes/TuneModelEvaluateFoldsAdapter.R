#' @title Adaptar um Ponto da Busca Bayesiana à Avaliação nos Folds
#'
#' @usage
#' TuneModelEvaluateFoldsAdapter(
#'   colsample_bytree = 0.7285,
#'   learning_rate_log10 = 1.5005,
#'   max_depth = 3L,
#'   min_child_weight_log2 = 0.7213,
#'   min_split_loss_log1p = 0.8319,
#'   subsample = 0.9909,
#'   reg_lambda_log2 = 1.3515
#' )
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Função objetivo passada a `rBayesianOptimization::BayesianOptimization()`: recebe um
#' ponto do espaço de busca, nas escalas transformadas, converte-o para a escala do
#' XGBoost e devolve a AUC-PR média dos folds.
#'
#' @details
#' Os parâmetros fixos da execução (`splits`, threads, classes e hiperparâmetros não
#' otimizados) são lidos da opção `predyTuneParams`, registrada por `TuneModel()`. A
#' leitura por opção substitui a definição da função objetivo dentro de `TuneModel()`,
#' de acordo com o padrão do projeto de uma função por arquivo.
#'
#' Conversões:
#' \deqn{\eta = 10^{u_1}, \quad w = 2^{u_2}, \quad \gamma = e^{u_3} - 1, \quad \lambda = 2^{u_4}}
#' em que \eqn{u_1}, \eqn{u_2}, \eqn{u_3} e \eqn{u_4} são `learning_rate_log10`,
#' `min_child_weight_log2`, `min_split_loss_log1p` e `reg_lambda_log2`; `max_depth` é
#' arredondado.
#'
#' Com a opção `predy_tune_debug`, cada avaliação é registrada pelo pacote `logger` no
#' namespace `debugger`, com os hiperparâmetros, o resultado e o tempo.
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.2.0 do projeto, extraída de `TuneModel()`, em estágio
#' homologado.
#'
#' @section Efeitos Colaterais:
#' - incrementa a opção `tmpCount`, contador de avaliações.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(TuneModelEvaluateFoldsAdapter, prefix = "##", code = FALSE, narrow = TRUE),
#'   "TuneModelEvaluateFoldsAdapter_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(TuneModelEvaluateFoldsAdapter, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "TuneModelEvaluateFoldsAdapter_dependencias")`
#'
#' @param colsample_bytree Proporção de colunas por árvore.
#' @param learning_rate_log10 Logaritmo decimal da taxa de aprendizado.
#' @param max_depth Profundidade máxima da árvore.
#' @param min_child_weight_log2 Logaritmo binário da soma mínima de hessianos.
#' @param min_split_loss_log1p \eqn{\log(1 + \gamma)}.
#' @param subsample Proporção de linhas por árvore.
#' @param reg_lambda_log2 Logaritmo binário da penalidade L2.
#'
#' @returns Lista com `Score` (AUC-PR média) e `Pred` (`0L`), formato exigido por
#'   `BayesianOptimization()`.
#'
#' @family Hyperparameter Tuning
#'
#' @seealso \code{\link{TuneModel}}, \code{\link{TuneModelEvaluateXGBoostFolds}},
#'   \code{\link{TuneModelBoundsXGBoost}}
#'
#' @references
#' Snoek, J., Larochelle, H., & Adams, R. P. (2012). Practical Bayesian Optimization of
#' Machine Learning Algorithms. Advances in Neural Information Processing Systems 25.
#' \url{https://arxiv.org/abs/1206.2944}
#'
#' @examples
#' \dontrun{
#' options(predyTuneParams = params)
#' TuneModelEvaluateFoldsAdapter()
#' }
#'
#' @importFrom logger log_debug
#'
#' @export
TuneModelEvaluateFoldsAdapter <- function(
    colsample_bytree = 0.7285,
    learning_rate_log10 = 1.5005,
    max_depth = 3L,
    min_child_weight_log2 = 0.7213,
    min_split_loss_log1p = 0.8319,
    subsample = 0.9909,
    reg_lambda_log2 = 1.3515
){
  ## Parametros fixos da execucao
  # Registrados por TuneModel
  params <- getOption("predyTuneParams")

  ## Conversao para a escala do XGBoost
  # Hiperparametros do candidato
  params$colsample_bytree <- as.double(colsample_bytree)
  params$learning_rate    <- as.double(10^learning_rate_log10)
  params$max_depth        <- as.integer(round(max_depth, digits = 0L))
  params$min_child_weight <- as.double(2^min_child_weight_log2)
  params$min_split_loss   <- as.double(expm1(min_split_loss_log1p))
  params$reg_lambda       <- as.double(2^reg_lambda_log2)
  params$subsample        <- as.double(subsample)

  ## Avaliacao nos folds
  # AUC-PR media do candidato
  inicio <- Sys.time()
  candidateResult <- TuneModelEvaluateXGBoostFolds(params)
  iteracao <- getOption("tmpCount", 0L) + 1L

  ## Registro de depuracao
  # Hiperparametros, resultado e tempo
  if(isTRUE(GetOption("predy_tune_debug"))){
    logger::log_debug(
      namespace = "debugger",
      "iteracao {iteracao} | eta {params$learning_rate} | max_depth {params$max_depth} | ",
      "min_child_weight {params$min_child_weight} | gamma {params$min_split_loss} | ",
      "lambda {params$reg_lambda} | subsample {params$subsample} | ",
      "colsample_bytree {params$colsample_bytree} | score {candidateResult$Score} | ",
      "tempo {round(as.numeric(difftime(Sys.time(), inicio, units = 'mins')), 2)} min"
    )
  }
  # Atualiza o contador de iteracoes da otimizacao
  options(tmpCount = iteracao)

  ## Retorno
  # Retorna o resultado do candidato
  return(candidateResult)
}
####
## Fim
#
