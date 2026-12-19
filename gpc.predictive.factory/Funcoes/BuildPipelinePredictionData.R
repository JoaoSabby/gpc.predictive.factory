#' @title Construir o Pipeline de Dados para Predição
#'
#' @usage
#' BuildPipelinePredictionData()
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Cria os nodes de feature engineering da base de predição: verificação e registro da
#' geração de features, definição dos clientes válidos, geração de cada lineage,
#' consolidação na feature store e carga da feature store no DuckDB em memória.
#'
#' @details
#' A estrutura espelha `BuildPipelineHistoricalData()`, com as datas de predição
#' (`dataPredictionFeatures`, `dataPredictionFeaturesSummary`,
#' `dataPredictionFeaturesSnapshot` e `dataPredictionFeaturesLandmark`) e o sufixo
#' `PREDICAO`. Não há target: o evento da janela de predição ainda não ocorreu.
#'
#' Reaproveitamento do contexto: quando a geração de features de predição já foi
#' publicada no Oracle Database (`featureGenerationProcessedPredicao = TRUE`), a
#' definição dos clientes válidos, as lineages e a composição da feature store retornam
#' sem executar, e a feature store é lida do DuckDB nativo. Esse caso é comum quando
#' várias learning tasks rodam sobre a mesma data de referência.
#'
#' @section Nodes do Pipeline:
#' | Node | Comando | Depende de |
#' |---|---|---|
#' | `featureGenerationProcessedPredicao` | `CheckFeatureGenerationExists()` | `tablesInitialized` |
#' | `featureGenerationPredicao` | `Publish_ML_FEATURE_GENERATION()` | `featureGenerationProcessedPredicao` |
#' | `tabelaClientesValidosPredicao` | `DefineValidCustomers()` | `featureGenerationProcessedPredicao` |
#' | `predictionLineageTable_{X}` | `GenerateFeatureLineage_IM_ML_{X}()` | `tabelaClientesValidosPredicao`, `featureGenerationPredicao` |
#' | `predictionTable_FEATURE_STORE` | `Generate_IM_ML_FEATURE_STORE()` | lineages de predição |
#' | `featureStorePredicao` | `Publish_ML_FEATURE_STORE()` | `predictionTable_FEATURE_STORE`, `featureGenerationPredicao` |
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(BuildPipelinePredictionData,
#'   max_depth = 2, show_imports = "packages", lines = FALSE),
#'   "BuildPipelinePredictionData_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto e revista na versão 0.2.0
#' (reaproveitamento por `featureGenerationProcessed`, carga da feature store no
#' DuckDB), em estágio homologado.
#'
#' @section Efeitos Colaterais:
#' - escreve no console a etapa de progresso por meio de `ShowPipelineBuildMessage()`.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(BuildPipelinePredictionData, prefix = "##", code = FALSE, narrow = TRUE),
#'   "BuildPipelinePredictionData_fluxo")`
#'
#' @returns Lista invisível de objetos `tar_target`, incluindo os nodes gerados por
#'   `tar_map()`.
#'
#' @family Construção do Pipeline
#'
#' @seealso \code{\link{BuildPipelineHistoricalData}},
#'   \code{\link{BuildPipelinePrediction}},
#'   \code{\link{CheckFeatureGenerationExists}}, \code{\link{Publish_ML_FEATURE_STORE}}
#'
#' @references
#' Landau, W. M. (2021). The targets R package: a dynamic Make-like function-oriented
#' pipeline toolkit for reproducibility and high-performance computing. Journal of Open
#' Source Software, 6(57), 2959.
#' \url{https://doi.org/10.21105/joss.02959}
#'
#' @examples
#' \dontrun{
#' listPipelinePredictingData <- BuildPipelinePredictionData()
#' }
#'
#' @importFrom rlang syms
#' @importFrom tarchetypes tar_map
#' @importFrom targets tar_resources tar_resources_crew tar_target
#'
#' @export
BuildPipelinePredictionData <- function(){

  ## Lineages registradas no ambiente
  # Funcoes GenerateFeatureLineage_IM_ML_* em ordem alfabetica
  funcoesLineage <- ls(pattern = "^GenerateFeatureLineage_IM_ML_", sorted = TRUE, envir = .GlobalEnv)
  # Nomes dos nodes de lineage de predicao
  nodesLineage <- str_c("predictionLineageTable_", str_remove(funcoesLineage, "GenerateFeatureLineage_IM_ML_"))

  ## Construcao dos nodes
  # Nodes de feature engineering da predicao
  listPipelinePredictingData <- list(
    tar_target(
      description = glue("Verifica se a geracao de features de predicao {dataPredictionFeatures} ja foi publicada no Oracle"),
      name = featureGenerationProcessedPredicao,
      command = CheckFeatureGenerationExists(
        tablesInitialized = tablesInitialized,
        dataFeatures = dataPredictionFeatures,
        summaryWindow = summaryWindow,
        landmarkWindow = landmarkWindow
      ),
      deployment = "worker"
    ),
    tar_target(
      description = glue("Registra a geracao de features de predicao {dataPredictionFeatures}"),
      name = featureGenerationPredicao,
      command = Publish_ML_FEATURE_GENERATION(
        dataFeatures = dataPredictionFeatures,
        summaryWindow = summaryWindow,
        landmarkWindow = landmarkWindow,
        featureGenerationProcessed = featureGenerationProcessedPredicao
      ),
      deployment = "worker"
    ),
    tar_target(
      description = glue("Definicao dos clientes validos para predicao na referencia {dataPredictionFeatures}"),
      name = tabelaClientesValidosPredicao,
      command = DefineValidCustomers(
        sufixoTabela = "PREDICAO",
        featureGenerationProcessed = featureGenerationProcessedPredicao,
        summaryWindow = summaryWindow,
        landmarkWindow = landmarkWindow,
        dataReferencia = dataPredictionFeatures,
        dataFeaturesSummary = dataPredictionFeaturesSummary,
        dataFeaturesSnapshot = dataPredictionFeaturesSnapshot,
        dataFeaturesLandmark = dataPredictionFeaturesLandmark
      ),
      deployment = "worker"
    ),
    tar_map(
      values = tibble(Function = funcoesLineage) |>
        mutate(
          Lineage = str_remove(Function, "GenerateFeatureLineage_IM_ML_"),
          Function = rlang::syms(Function),
          Description = glue("Geracao da lineage {Lineage} na tabela IM_ML_{Lineage}_PREDICAO")
        ),
      names = Lineage,
      descriptions = Description,
      delimiter = "_",
      tar_target(
        name = predictionLineageTable,
        command = {
          featureGenerationPredicao
          Function(
            sufixoTabela = "PREDICAO",
            tabelaClientesValidos = tabelaClientesValidosPredicao,
            dataFeatures = dataPredictionFeatures,
            summaryWindow = summaryWindow,
            landmarkWindow = landmarkWindow,
            dataFeaturesSummary = dataPredictionFeaturesSummary,
            dataFeaturesSnapshot = dataPredictionFeaturesSnapshot,
            dataFeaturesLandmark = dataPredictionFeaturesLandmark,
            featureGenerationProcessed = featureGenerationProcessedPredicao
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
      description = "Consolida as lineages de predicao na tabela IM_ML_FEATURE_STORE_PREDICAO do Oracle",
      name = predictionTable_FEATURE_STORE,
      command = Generate_IM_ML_FEATURE_STORE(
        sufixoTabela = "PREDICAO",
        nomesTabelas = list(!!!rlang::syms(nodesLineage)),
        tabelaClientesValidos = tabelaClientesValidosPredicao,
        dataFeatures = dataPredictionFeatures,
        summaryWindow = summaryWindow,
        landmarkWindow = landmarkWindow,
        dataFeaturesSummary = dataPredictionFeaturesSummary,
        dataFeaturesSnapshot = dataPredictionFeaturesSnapshot,
        dataFeaturesLandmark = dataPredictionFeaturesLandmark,
        featureGenerationProcessed = featureGenerationProcessedPredicao
      ),
      deployment = "worker"
    )),
    tar_target(
      description = "Carrega a feature store de predicao em im.ML_FEATURE_STORE",
      name = featureStorePredicao,
      command = Publish_ML_FEATURE_STORE(
        table_FEATURE_STORE = predictionTable_FEATURE_STORE,
        featureGeneration = featureGenerationPredicao,
        featureGenerationProcessed = featureGenerationProcessedPredicao
      ),
      deployment = "worker"
    )
  )

  ## Exibicao da etapa de progresso
  # Mensagem padronizada
  ShowPipelineBuildMessage("feature engineering dos dados usados na predicao")

  ## Retorno da lista de nodes
  # Retorna lista do pipeline
  return(invisible(listPipelinePredictingData))
}
####
## Fim
#
