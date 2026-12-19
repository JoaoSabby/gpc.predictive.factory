#' @title Publicar o Modelo como Objeto Vetiver
#'
#' @usage
#' PublishVetiverModel(fileModel, performanceMetrics, modelRunConfig)
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Cria o objeto `vetiver_model` a partir do modelo XGBoost final e o grava, versionado,
#' no board de pastas do vetiver, dentro da pasta do modelo (`vetiverPath`).
#'
#' @details
#' O vetiver padroniza o armazenamento, o versionamento e a implantação de modelos
#' preditivos. O objeto reúne o booster, o protótipo das features (nomes e
#' tipos esperados na predição) e os metadados da execução: identificador do modelo,
#' target, data de referência, janelas e métricas do holdout.
#'
#' O board é uma pasta (`pins::board_folder()`), em `Dados/<idModel>/vetiver_board`,
#' dentro do store do `targets`; a remoção do store remove também o board. O modelo de
#' referência continua sendo o JSON do XGBoost em `ML_MODEL_ARTIFACT`
#' (`FIT_MODEL_XGBOOST_BINARY_LOGISTIC`); o objeto vetiver é a
#' camada de implantação e a base do model card (`PublishVetiverModelCard()`), e prepara
#' a integração futura com o MLflow.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(PublishVetiverModel, prefix = "##", code = FALSE,
#'   narrow = TRUE), "PublishVetiverModel_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(PublishVetiverModel, max_depth = 2,
#'   show_imports = "packages", lines = FALSE), "PublishVetiverModel_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.2.0 do projeto, em estágio homologado.
#'
#' @section Efeitos Colaterais:
#' - grava uma nova versão do pin `<idModel>` em `modelRunConfig$paths$vetiverPath`.
#'
#' @param fileModel Caminho do arquivo do modelo, devolvido por `FitModel()`.
#' @param performanceMetrics Data frame com `METRIC` e `ESTIMATE`, devolvido por
#'   `EvaluateModel()`.
#' @param modelRunConfig Lista de configuração da execução
#'   (`LoadPredictiveModelRunConfig()`).
#'
#' @returns Lista com `board` (pasta do board), `name` (nome do pin) e `version` (versão
#'   gravada).
#'
#' @family Publicação do Modelo
#'
#' @seealso \code{\link{PublishVetiverModelCard}}, \code{\link{FitModel}},
#'   \code{\link{LoadModelXGBoost}}
#'
#' @references
#' Posit. vetiver: Version, Share, Deploy, and Monitor Models.
#' \url{https://vetiver.posit.co/}
#'
#' Posit. pins: Pin, Discover, and Share Resources. \url{https://pins.rstudio.com/}
#'
#' @examples
#' \dontrun{
#' vetiverModel <- PublishVetiverModel(fileModel, performanceMetrics, modelRunConfig)
#' }
#'
#' @importFrom pins board_folder pin_versions
#' @importFrom stats setNames
#' @importFrom vetiver vetiver_model vetiver_pin_write
#'
#' @export
PublishVetiverModel <- function(fileModel, performanceMetrics, modelRunConfig){
  ## Modelo
  # Carrega o booster gravado por FitModel()
  fittedModel <- LoadModelXGBoost(fileModel)

  ## Objeto vetiver
  # Booster, descricao e metadados da execucao
  vetiverModel <- vetiver::vetiver_model(
    model = fittedModel,
    model_name = modelRunConfig$idModel,
    description = modelRunConfig$descricao,
    metadata = list(
      target = modelRunConfig$configs$targetModel,
      data_referencia = modelRunConfig$configs$dataReferencia,
      prediction_horizon = modelRunConfig$configs$predictionHorizon,
      summary_window = modelRunConfig$configs$summaryWindow,
      landmark_window = modelRunConfig$configs$landmarkWindow,
      learning_task = modelRunConfig$projeto_preditivo,
      metrics = stats::setNames(as.list(performanceMetrics$ESTIMATE), performanceMetrics$METRIC)
    )
  )

  ## Gravacao no board
  # Board de pastas versionado dentro da pasta do modelo
  board <- pins::board_folder(modelRunConfig$paths$vetiverPath, versioned = TRUE)
  vetiver::vetiver_pin_write(board = board, vetiver_model = vetiverModel)
  versoes <- pins::pin_versions(board, modelRunConfig$idModel)

  ## Retorno
  # Localizacao do pin e versao gravada
  return(list(
    board = modelRunConfig$paths$vetiverPath,
    name = modelRunConfig$idModel,
    version = versoes$version[which.max(versoes$created)]
  ))
}
####
## Fim
#
