#' @title Construir o Pipeline de Predição
#'
#' @usage
#' BuildPipelinePrediction()
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Cria os nodes que preparam a base de predição com o filtro de features do modelo e
#' calculam as probabilidades de cada cliente.
#'
#' @details
#' A base de predição é preparada por `PredictModelData()`, que aplica a mesma
#' imputação de `PreprocessFeatures()` e a mesma projeção SQL guardada no artefato
#' `SELECT_FEATURES_FILTER`. Assim, as colunas e categorias vistas pelo modelo na
#' predição são exatamente as do treino; categorias inexistentes no treino resultam em
#' zero em todas as colunas one-hot da feature.
#'
#' @section Nodes do Pipeline:
#' | Node | Comando | Depende de |
#' |---|---|---|
#' | `predictionData` | `PredictModelData()` | `featureStorePredicao`, `featureGenerationPredicao`, `selectFeaturesFilter` |
#' | `predictionResults` | `PredictModel()` | `fileModel`, `predictionData`, `selectFeaturesFilter` |
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(BuildPipelinePrediction,
#'   max_depth = 2, show_imports = "packages", lines = FALSE),
#'   "BuildPipelinePrediction_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto e revista na versão 0.2.0
#' (`PredictModelData()` com o filtro de features), em estágio homologado.
#'
#' @section Efeitos Colaterais:
#' - escreve no console a etapa de progresso por meio de `ShowPipelineBuildMessage()`.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(BuildPipelinePrediction, prefix = "##", code = FALSE, narrow = TRUE),
#'   "BuildPipelinePrediction_fluxo")`
#'
#' @returns Lista invisível de objetos `tar_target`.
#'
#' @family Construção do Pipeline
#'
#' @seealso \code{\link{PredictModelData}}, \code{\link{PredictModel}},
#'   \code{\link{SelectFeatures}}
#'
#' @references
#' Kaufman, S., Rosset, S., Perlich, C., & Stitelman, O. (2012). Leakage in data mining:
#' Formulation, detection, and avoidance. ACM Transactions on Knowledge Discovery from
#' Data, 6(4), 15.
#' \url{https://doi.org/10.1145/2382577.2382579}
#'
#' @examples
#' \dontrun{
#' listPipelinePredicting <- BuildPipelinePrediction()
#' }
#'
#' @importFrom targets tar_target
#'
#' @export
BuildPipelinePrediction <- function(){

  ## Construcao dos nodes
  # Nodes de predicao
  listPipelinePredicting <- list(
    tar_target(
      description = "Prepara im.PREDICTION_DATA com a imputacao e a projecao das features do modelo",
      name = predictionData,
      command = PredictModelData(
        featureStore = featureStorePredicao,
        featureGeneration = featureGenerationPredicao,
        selectFeaturesFilter = selectFeaturesFilter
      ),
      deployment = "worker"
    ),
    tar_target(
      description = glue("Infere predicoes do modelo {idModel} de {dataPredictionHorizonStart} ate {dataPredictionHorizonLimit}"),
      name = predictionResults,
      command = PredictModel(
        fileModel = fileModel,
        predictionData = predictionData,
        selectFeaturesFilter = selectFeaturesFilter
      )
    )
  )

  ## Exibicao da etapa de progresso
  # Mensagem padronizada
  ShowPipelineBuildMessage("processamento e geracao das predicoes")

  ## Retorno da lista de nodes
  # Retorna lista do pipeline
  return(invisible(listPipelinePredicting))
}
####
## Fim
#
