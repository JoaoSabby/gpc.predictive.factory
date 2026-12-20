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
#' A learning task pode definir `Filter_PREDICTION(predictionScores, table_TARGET,
#' dataTargetLimit)`, que devolve as predições sem os clientes que não devem ser pontuados
#' (por exemplo, os que já tiveram o evento, que não se repete). Com ela, a predição de
#' `PredictModel()` vira o node `predictionScores` e o resultado do filtro, o node
#' `predictionResults`. O filtro age só sobre as predições: a geração de features de
#' predição é compartilhada entre as learning tasks e continua com todos os clientes
#' válidos.
#'
#' @section Nodes do Pipeline:
#' | Node | Comando | Depende de |
#' |---|---|---|
#' | `predictionData` | `PredictModelData()` | `featureStorePredicao`, `featureGenerationPredicao`, `selectFeaturesFilter` |
#' | `predictionResults` (ou `predictionScores`, com filtro) | `PredictModel()` | `fileModel`, `predictionData`, `selectFeaturesFilter` |
#' | `predictionResults`, só com filtro | `Filter_PREDICTION()` | `predictionScores`, `table_TARGET`, `dataTargetLimit` |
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
#' @importFrom targets tar_target tar_target_raw
#'
#' @export
BuildPipelinePrediction <- function(){

  ## Filtro opcional da learning task
  # Com Filter_PREDICTION() na learning task, a predicao bruta (predictionScores) passa
  # pelo filtro antes de virar predictionResults
  possuiFiltro <- exists("Filter_PREDICTION", envir = .GlobalEnv, inherits = FALSE)
  nodePredicao <- "predictionResults"
  if(possuiFiltro){
    nodePredicao <- "predictionScores"
  }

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
    tar_target_raw(
      description = glue("Infere predicoes do modelo {idModel} de {dataPredictionHorizonStart} ate {dataPredictionHorizonLimit}"),
      name = nodePredicao,
      command = quote(
        PredictModel(
          fileModel = fileModel,
          predictionData = predictionData,
          selectFeaturesFilter = selectFeaturesFilter
        )
      )
    )
  )

  # Filtro da learning task; table_TARGET garante os historicos atualizados ate a
  # data de referencia
  if(possuiFiltro){
    listPipelinePredicting <- c(
      listPipelinePredicting,
      list(
        tar_target(
          description = "Aplica o filtro da learning task as predicoes",
          name = predictionResults,
          command = Filter_PREDICTION(
            predictionScores = predictionScores,
            table_TARGET = table_TARGET,
            dataTargetLimit = dataTargetLimit
          ),
          deployment = "worker"
        )
      )
    )
  }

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
