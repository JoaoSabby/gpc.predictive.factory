#' @title Construir o Pipeline de Dados Históricos para Modelagem
#'
#' @usage
#' BuildPipelineHistoricalData()
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Cria os nodes de feature engineering da base de treino: verificação e registro da
#' geração de features, definição dos clientes válidos, geração de cada lineage,
#' consolidação na feature store, carga da feature store no DuckDB em memória, geração
#' do target e consolidação dos dados históricos.
#'
#' @details
#' As lineages são descobertas dinamicamente: `tar_map()` cria um node para cada função do
#' ambiente global cujo nome começa com `GenerateFeatureLineage_IM_ML_`. O nome de cada
#' node é `trainingLineageTable_{X}`, em que `{X}` é o sufixo da função (por exemplo,
#' `RFM`). Uma nova lineage passa a fazer parte do pipeline apenas pela criação da função
#' correspondente em `Funcoes/`.
#'
#' Reaproveitamento do contexto: `featureGenerationProcessedTreino` indica se a geração
#' de features do contexto já foi publicada no Oracle Database. O valor é passado às
#' lineages, à composição da feature store e à publicação, que retornam sem executar e
#' leem a feature store do DuckDB nativo. Os nodes continuam no grafo e são concluídos
#' normalmente, o que mantém as dependências e o registro de execução de cada node.
#'
#' Os clientes válidos de treino são sempre definidos, pois são a base do target.
#'
#' ::: {.callout-note}
#' <i class="fa-solid fa-link"></i> **Dependência da learning task:**
#' `Generate_TARGET()` não pertence à Predictive Factory: é definida por cada learning
#' task (por exemplo, `gpc.predictive.of_inflow/Funcoes`).
#' :::
#'
#' @section Nodes do Pipeline:
#' | Node | Comando | Depende de |
#' |---|---|---|
#' | `featureGenerationProcessedTreino` | `CheckFeatureGenerationExists()` | `tablesInitialized` |
#' | `featureGenerationTreino` | `Publish_ML_FEATURE_GENERATION()` | `featureGenerationProcessedTreino` |
#' | `tabelaClientesValidosTreino` | `DefineValidCustomers()` | configuração |
#' | `trainingLineageTable_{X}` | `GenerateFeatureLineage_IM_ML_{X}()` | `tabelaClientesValidosTreino`, `featureGenerationTreino` |
#' | `modelingTable_FEATURE_STORE` | `Generate_IM_ML_FEATURE_STORE()` | lineages de treino |
#' | `featureStoreTreino` | `Publish_ML_FEATURE_STORE()` | `modelingTable_FEATURE_STORE`, `featureGenerationTreino` |
#' | `table_TARGET` | `Generate_TARGET()` | `tabelaClientesValidosTreino` |
#' | `historicalData` | `ConsolidateHistoricalData()` | `table_TARGET`, `featureStoreTreino` |
#'
#' Todos os nodes usam `deployment = "worker"`; as lineages usam o controlador `crew`
#' `GenerateFeatureLineage`.
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(BuildPipelineHistoricalData,
#'   max_depth = 2, show_imports = "packages", lines = FALSE),
#'   "BuildPipelineHistoricalData_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto e revista na versão 0.2.0
#' (reaproveitamento por `featureGenerationProcessed` em substituição a `tar_skip()`,
#' carga da feature store no DuckDB), em estágio homologado.
#'
#' @section Efeitos Colaterais:
#' - escreve no console a etapa de progresso por meio de `ShowPipelineBuildMessage()`;
#' - depende dos objetos globais de datas e janelas publicados por
#'   `LoadPredictiveModelRunConfig()` (por exemplo, `dataModelFeatures` e
#'   `summaryWindow`).
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(BuildPipelineHistoricalData, prefix = "##", code = FALSE, narrow = TRUE),
#'   "BuildPipelineHistoricalData_fluxo")`
#'
#' @returns Lista invisível de objetos `tar_target`, incluindo os nodes gerados por
#'   `tar_map()`.
#'
#' @family Construção do Pipeline
#'
#' @seealso \code{\link{BuildPipeline}}, \code{\link{CheckFeatureGenerationExists}},
#'   \code{\link{DefineValidCustomers}}, \code{\link{Generate_IM_ML_FEATURE_STORE}},
#'   \code{\link{Publish_ML_FEATURE_STORE}}, \code{\link{ConsolidateHistoricalData}},
#'   \code{\link[tarchetypes]{tar_map}}
#'
#' @references
#' Landau, W. M. (2021). The targets R package: a dynamic Make-like function-oriented
#' pipeline toolkit for reproducibility and high-performance computing. Journal of Open
#' Source Software, 6(57), 2959.
#' \url{https://doi.org/10.21105/joss.02959}
#'
#' tarchetypes: Static branching with tar_map.
#' \url{https://docs.ropensci.org/tarchetypes/reference/tar_map.html}
#'
#' @examples
#' \dontrun{
#' # Pré-condição: funções carregadas e configuração publicada por LoadPredictiveModelRunConfig()
#' listPipelineTrainingData <- BuildPipelineHistoricalData()
#' }
#'
#' @importFrom rlang syms
#' @importFrom tarchetypes tar_map
#' @importFrom targets tar_resources tar_resources_crew tar_target
#'
#' @export
BuildPipelineHistoricalData <- function(){

  ## Lineages registradas no ambiente
  # Funcoes GenerateFeatureLineage_IM_ML_* em ordem alfabetica
  funcoesLineage <- ls(pattern = "^GenerateFeatureLineage_IM_ML_", sorted = TRUE, envir = .GlobalEnv)
  # Nomes dos nodes de lineage de treino
  nodesLineage <- str_c("trainingLineageTable_", str_remove(funcoesLineage, "GenerateFeatureLineage_IM_ML_"))

  ## Construcao dos nodes
  # Nodes de feature engineering do treino
  listPipelineTrainingData <- list(
    tar_target(
      description = glue("Verifica se a geracao de features de treino {dataModelFeatures} ja foi publicada no Oracle"),
      name = featureGenerationProcessedTreino,
      command = CheckFeatureGenerationExists(
        tablesInitialized = tablesInitialized,
        dataFeatures = dataModelFeatures,
        summaryWindow = summaryWindow,
        landmarkWindow = landmarkWindow
      ),
      deployment = "worker"
    ),
    tar_target(
      description = glue("Registra a geracao de features de treino {dataModelFeatures}"),
      name = featureGenerationTreino,
      command = Publish_ML_FEATURE_GENERATION(
        dataFeatures = dataModelFeatures,
        summaryWindow = summaryWindow,
        landmarkWindow = landmarkWindow,
        featureGenerationProcessed = featureGenerationProcessedTreino
      ),
      deployment = "worker"
    ),
    tar_target(
      description = glue("Definicao dos clientes validos para treino na referencia {dataModelFeatures}"),
      name = tabelaClientesValidosTreino,
      command = DefineValidCustomers(
        sufixoTabela = "TREINO",
        featureGenerationProcessed = FALSE,
        summaryWindow = summaryWindow,
        landmarkWindow = landmarkWindow,
        dataReferencia = dataModelFeatures,
        dataFeaturesSummary = dataModelFeaturesSummary,
        dataFeaturesSnapshot = dataModelFeaturesSnapshot,
        dataFeaturesLandmark = dataModelFeaturesLandmark
      ),
      deployment = "worker"
    ),
    tar_map(
      values = tibble(Function = funcoesLineage) |>
        mutate(
          Lineage = str_remove(Function, "GenerateFeatureLineage_IM_ML_"),
          Function = syms(Function),
          Description = glue("Geracao da lineage {Lineage} na tabela IM_ML_{Lineage}_TREINO")
        ),
      names = Lineage,
      descriptions = Description,
      delimiter = "_",
      tar_target(
        name = trainingLineageTable,
        command = {
          featureGenerationTreino
          Function(
            sufixoTabela = "TREINO",
            tabelaClientesValidos = tabelaClientesValidosTreino,
            dataFeatures = dataModelFeatures,
            summaryWindow = summaryWindow,
            landmarkWindow = landmarkWindow,
            dataFeaturesSummary = dataModelFeaturesSummary,
            dataFeaturesSnapshot = dataModelFeaturesSnapshot,
            dataFeaturesLandmark = dataModelFeaturesLandmark,
            featureGenerationProcessed = featureGenerationProcessedTreino
          )
        },
        resources = tar_resources(
          crew = tar_resources_crew(
            controller = "GenerateFeatureLineage"
          )
        ),
        deployment = "worker"
      )
    ),
    # inject avalia o !!! no ambiente desta funcao (nodesLineage); sem ele, o targets
    # avaliaria a injecao no ambiente global, onde nodesLineage nao existe
    rlang::inject(tar_target(
      description = "Consolida as lineages de treino na tabela IM_ML_FEATURE_STORE_TREINO do Oracle",
      name = modelingTable_FEATURE_STORE,
      command = Generate_IM_ML_FEATURE_STORE(
        sufixoTabela = "TREINO",
        nomesTabelas = list(!!!rlang::syms(nodesLineage)),
        tabelaClientesValidos = tabelaClientesValidosTreino,
        dataFeatures = dataModelFeatures,
        summaryWindow = summaryWindow,
        landmarkWindow = landmarkWindow,
        dataFeaturesSummary = dataModelFeaturesSummary,
        dataFeaturesSnapshot = dataModelFeaturesSnapshot,
        dataFeaturesLandmark = dataModelFeaturesLandmark,
        featureGenerationProcessed = featureGenerationProcessedTreino
      ),
      deployment = "worker"
    )),
    tar_target(
      description = "Carrega a feature store de treino em im.ML_FEATURE_STORE",
      name = featureStoreTreino,
      command = Publish_ML_FEATURE_STORE(
        table_FEATURE_STORE = modelingTable_FEATURE_STORE,
        featureGeneration = featureGenerationTreino,
        featureGenerationProcessed = featureGenerationProcessedTreino
      ),
      deployment = "worker"
    ),
    tar_target(
      description = glue("Geracao do TARGET {targetModel} referente {dataReferencia}"),
      name = table_TARGET,
      command = Generate_TARGET(
        tabelaClientesValidosTreino = tabelaClientesValidosTreino,
        targetModel = targetModel,
        dataReferencia = dataReferencia,
        dataTargetStart = dataTargetStart,
        dataTargetLimit = dataTargetLimit,
        predictionHorizon = predictionHorizon
      ),
      deployment = "worker"
    ),
    tar_target(
      description = glue("Consolida features e TARGET {targetModel} em im.HISTORICAL_DATA"),
      name = historicalData,
      command = ConsolidateHistoricalData(
        table_TARGET = table_TARGET,
        featureStore = featureStoreTreino,
        featureGeneration = featureGenerationTreino
      ),
      deployment = "worker"
    )
  )

  ## Exibicao da etapa de progresso
  # Mensagem padronizada
  ShowPipelineBuildMessage("feature engineering dos dados usados na modelagem")

  ## Retorno da lista de nodes
  # Retorna lista do pipeline
  return(invisible(listPipelineTrainingData))
}
####
## Fim
#
