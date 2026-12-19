#' @title Construir o Pipeline de Modelagem Preditiva
#'
#' @usage
#' BuildPipelineModeling()
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Cria os nodes de modelagem: data preprocessing, divisão da amostra, feature
#' selection, hyperparameter tuning, ajuste do modelo e avaliação no holdout.
#'
#' @details
#' A preparação dos dados ocorre em SQL no DuckDB em memória (`im`), sem trazer a base ao
#' R; o R recebe, por Arrow, apenas as matrizes de cada etapa do XGBoost. Os nomes seguem
#' o padrão `data*` para tabelas sem divisão e `*Set` para tabelas com divisão.
#'
#' ```{mermaid}
#' flowchart LR
#'   H[(im.HISTORICAL_DATA)] -->|PreprocessFeatures| M[(im.DATA_MODEL)]
#'   M -->|ResampleDataModel| S[(im.SPLIT_SET)]
#'   S -->|SelectFeatures| F[/selectFeaturesFilter/]
#'   S & F -->|TuneModel| P[/hyperParams/]
#'   S & F & P -->|FitModel| X[/fileModel/]
#'   S & F & X -->|EvaluateModel| E[/performanceMetrics/]
#'   X -->|EvaluateModelFeatureImportanceXGBoost| I[/featureImportance/]
#' ```
#'
#' @section Nodes do Pipeline:
#' | Node | Comando | Resultado |
#' |---|---|---|
#' | `dataModel` | `PreprocessFeatures()` | `im.DATA_MODEL`: missing values imputation |
#' | `splitSet` | `ResampleDataModel()` | `im.SPLIT_SET`: `SPLIT_ROLE` (`TRAIN`, `VALID`, `TEST`) e `FOLD_ID` |
#' | `selectFeaturesFilter` | `SelectFeatures()` | artefato `SELECT_FEATURES_FILTER` |
#' | `hyperParams` | `TuneModel()` | melhores hiperparâmetros e histórico |
#' | `fileModel` | `FitModel()` | arquivo do modelo (`format = "file"`) |
#' | `performanceMetrics` | `EvaluateModel()` | métricas no holdout (`TEST`) |
#' | `featureImportance` | `EvaluateModelFeatureImportanceXGBoost()` | importância das features (gain, cover e frequency) |
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(BuildPipelineModeling,
#'   max_depth = 2, show_imports = "packages", lines = FALSE),
#'   "BuildPipelineModeling_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto e revista na versão 0.2.0 (preparação
#' em SQL no DuckDB, divisão determinística e filtro de features como artefato), em
#' estágio homologado.
#'
#' @section Efeitos Colaterais:
#' - escreve no console a etapa de progresso por meio de `ShowPipelineBuildMessage()`.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(BuildPipelineModeling, prefix = "##", code = FALSE, narrow = TRUE),
#'   "BuildPipelineModeling_fluxo")`
#'
#' @returns Lista invisível de objetos `tar_target`.
#'
#' @family Construção do Pipeline
#'
#' @seealso \code{\link{PreprocessFeatures}}, \code{\link{ResampleDataModel}},
#'   \code{\link{SelectFeatures}}, \code{\link{TuneModel}}, \code{\link{FitModel}},
#'   \code{\link{EvaluateModel}}
#'
#' @references
#' Brito, J. B. G. et al. (2024). A framework to improve churn prediction performance
#' in retail banking. Financial Innovation, 10, 17.
#' \url{https://doi.org/10.1186/s40854-023-00558-3}
#'
#' Kuhn, M., & Johnson, K. (2019). Feature Engineering and Selection: A Practical
#' Approach for Predictive Models. Chapman & Hall/CRC.
#' \url{https://doi.org/10.1201/9781315108230}
#'
#' @examples
#' \dontrun{
#' listPipelineModeling <- BuildPipelineModeling()
#' }
#'
#' @importFrom targets tar_target
#'
#' @export
BuildPipelineModeling <- function(){

  ## Construcao dos nodes
  # Nodes de modelagem
  listPipelineModeling <- list(
    tar_target(
      description = "Data preprocessing de im.HISTORICAL_DATA para im.DATA_MODEL",
      name = dataModel,
      command = PreprocessFeatures(
        historicalData = historicalData
      ),
      deployment = "worker"
    ),
    tar_target(
      description = "Divisao estratificada em treino, validacao, holdout e folds (im.SPLIT_SET)",
      name = splitSet,
      command = ResampleDataModel(
        dataModel = dataModel
      ),
      deployment = "worker"
    ),
    tar_target(
      description = "Feature selection por filtros na porcao de treino",
      name = selectFeaturesFilter,
      command = SelectFeatures(
        splitSet = splitSet
      ),
      deployment = "worker"
    ),
    tar_target(
      description = glue("Hyperparameter tuning para {GetOption('predy_engine_model')}"),
      name = hyperParams,
      command = TuneModel(
        splitSet = splitSet,
        selectFeaturesFilter = selectFeaturesFilter
      )
    ),
    tar_target(
      description = "Ajuste do modelo preditivo",
      name = fileModel,
      command = FitModel(
        splitSet = splitSet,
        selectFeaturesFilter = selectFeaturesFilter,
        hyperParams = hyperParams
      ),
      format = "file"
    ),
    tar_target(
      description = "Calcula o desempenho preditivo do modelo no holdout",
      name = performanceMetrics,
      command = EvaluateModel(
        fileModel = fileModel,
        splitSet = splitSet,
        selectFeaturesFilter = selectFeaturesFilter
      )
    ),
    tar_target(
      description = "Calcula a importancia das features do modelo final",
      name = featureImportance,
      command = EvaluateModelFeatureImportanceXGBoost(
        fileModel = fileModel
      )
    )
  )

  ## Exibicao da etapa de progresso
  # Mensagem padronizada
  ShowPipelineBuildMessage("construcao do modelo preditivo")

  ## Retorno da lista de nodes
  # Retorna lista do pipeline
  return(invisible(listPipelineModeling))
}
####
## Fim
#
