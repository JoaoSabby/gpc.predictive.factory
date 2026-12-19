#' @title Configurar a Execução do Modelo Preditivo
#'
#' @usage
#' ConfigurePredictiveModelRun(
#'   targetModel,
#'   dataReferencia,
#'   predictionHorizon,
#'   summaryWindow,
#'   landmarkWindow
#' )
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Gera o identificador do modelo, cria a estrutura de pastas da execução, calcula todas
#' as datas de treino e de predição a partir da data de referência e das janelas, grava a
#' configuração em YAML e registra o lock de execução.
#'
#' @details
#' O identificador `idModel` segue o padrão `ALVO_AAAAMM_Phh_Aaa_Hhh`, por exemplo
#' `DESERCAO_202601_P03_A06_H36`, com horizonte, agregação e histórico preenchidos com
#' zeros à esquerda até dois dígitos.
#'
#' As datas são derivadas da data de referência \eqn{d} (ajustada ao primeiro dia do mês),
#' do horizonte \eqn{h}, da janela de agregação \eqn{a} e da janela histórica \eqn{H}, em
#' meses. Sendo \eqn{\mathrm{fim}(x)} o último dia do mês de \eqn{x}:
#'
#' +----------------------------------+-----------------------+
#' | Data                             | Fórmula               |
#' +==================================+=======================+
#' | `dataReferencia`                 | $d$                   |
#' +----------------------------------+-----------------------+
#' | `dataTargetStart`                | $d - (h - 1)$         |
#' +----------------------------------+-----------------------+
#' | `dataTargetLimit`                | $\mathrm{fim}(d)$     |
#' +----------------------------------+-----------------------+
#' | `dataModelFeatures` ($f$)        | $d - h$               |
#' +----------------------------------+-----------------------+
#' | `dataModelFeaturesSummary`       | $f - (a - 1)$         |
#' +----------------------------------+-----------------------+
#' | `dataModelFeaturesLandmark`      | $f - (H - 1)$         |
#' +----------------------------------+-----------------------+
#' | `dataModelFeatures*Final`        | $\mathrm{fim}(f)$     |
#' +----------------------------------+-----------------------+
#' | `dataPredictionFeatures` ($p$)   | $d$                   |
#' +----------------------------------+-----------------------+
#' | `dataPredictionFeaturesSummary`  | $p - (a - 1)$         |
#' +----------------------------------+-----------------------+
#' | `dataPredictionFeaturesLandmark` | $p - (H - 1)$         |
#' +----------------------------------+-----------------------+
#' | `dataPredictionFeatures*Final`   | $\mathrm{fim}(p)$     |
#' +----------------------------------+-----------------------+
#' | `dataPredictionHorizonStart`     | $d + 1$               |
#' +----------------------------------+-----------------------+
#' | `dataPredictionHorizonLimit`     | $\mathrm{fim}(d + h)$ |
#' +----------------------------------+-----------------------+
#'
#' Assim, os preditores de treino terminam no mês imediatamente anterior à janela do alvo
#' de treino, o que evita vazamento temporal entre preditores e alvo.
#'
#' Os parâmetros operacionais (número de folds e threads) não fazem parte da
#' configuração: vêm das opções `predy_*` (`SetOptions()` e `GetOption()`).
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(ConfigurePredictiveModelRun, prefix = "##", code = FALSE,
#'   narrow = TRUE), "ConfigurePredictiveModelRun_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(ConfigurePredictiveModelRun,
#'   max_depth = 2, show_imports = "packages", lines = FALSE),
#'   "ConfigurePredictiveModelRun_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto, em estágio homologado.
#'
#' @section Efeitos Colaterais:
#' - cria, quando não existem, a pasta
#'   `{parSys$DirDados}gpc.predictive.factory/Dados/{idModel}` e as subpastas `eda`,
#'   `ema`, `_targets`, `vetiver_board`, `reports`, `artifacts`, `logs`, `logs/telemetry`,
#'   `logs/traces` e `logs/registry`;
#' - grava `_PredictiveModelRunConfig.yaml` na pasta do modelo, sobrescrevendo arquivo
#'   existente;
#' - define a variável de ambiente `GPC_PREDICTIVE_FACTORY_RUN_CONFIG` com `idModel`, lida
#'   depois por `LoadPredictiveModelRunConfig()`;
#' - cria o lock de execução por meio de `CreateRunLock()`;
#' - depende do objeto global `parSys`, carregado em `_Setup.R`.
#'
#' @param targetModel Vetor de caracteres de comprimento 1 com o nome do alvo de predição,
#'   já validado por `RunPipeline()`.
#' @param dataReferencia Data de referência (`Date` ou texto `"AAAA-MM-DD"`). É convertida
#'   para o primeiro dia do mês por `DataNoPrimeiroDia()`.
#' @param predictionHorizon Inteiro com o número de meses previstos à frente.
#' @param summaryWindow Inteiro com o número de meses de sumarização dos preditores.
#' @param landmarkWindow Inteiro com o número de meses de profundidade histórica.
#'
#' @returns Lista com os elementos `idModel`, `descricao`, `orquestrador`,
#'   `projeto_preditivo`, `configs` (parâmetros da execução),
#'   `datas` (datas em texto `"AAAA-MM-DD"`, conforme a tabela de detalhes) e `paths`
#'   (caminhos das pastas e dos arquivos de configuração `_targets.R`, `.Renviron`,
#'   `.Rprofile` e `Makevars`).
#'
#' @family Orquestração do Pipeline
#'
#' @seealso \code{\link{RunPipeline}}, \code{\link{LoadPredictiveModelRunConfig}},
#'   \code{\link[lubridate]{months}}, \code{\link[yaml]{write_yaml}}
#'
#' @references
#' Kaufman, S., Rosset, S., Perlich, C., & Stitelman, O. (2012). Leakage in data mining:
#' Formulation, detection, and avoidance. ACM Transactions on Knowledge Discovery from
#' Data, 6(4), 1-21.
#' \url{https://doi.org/10.1145/2382577.2382579}
#'
#' YAML Ain't Markup Language, versão 1.2.
#' \url{https://yaml.org/spec/1.2.2/}
#'
#' lubridate: Make Dealing with Dates a Little Easier.
#' \url{https://lubridate.tidyverse.org/}
#'
#' @examples
#' \dontrun{
#' # Pré-condição: ambiente carregado por _Setup.R (objeto parSys disponível)
#' modelRunConfig <- ConfigurePredictiveModelRun(
#'   targetModel = "DESERCAO",
#'   dataReferencia = as.Date("2026-01-01"),
#'   predictionHorizon = 3L,
#'   summaryWindow = 6L,
#'   landmarkWindow = 36L
#' )
#' modelRunConfig$datas$dataModelFeatures
#' }
#'
#' @importFrom glue glue
#' @importFrom lubridate months
#' @importFrom yaml write_yaml
#'
#' @export
ConfigurePredictiveModelRun <- function(
    targetModel,
    dataReferencia,
    predictionHorizon,
    summaryWindow,
    landmarkWindow
){
  
  ## Identificacao do modelo
  # Configuracao que identifica o modelo preditivo (idModel)
  idModel <- str_c(
    targetModel,
    "_",  str_sub(str_remove_all(dataReferencia, "-"), end = 6L),
    "_P", str_pad(predictionHorizon, width = 2L, pad = "0"),
    "_A", str_pad(summaryWindow, width = 2L, pad = "0"),
    "_H", str_pad(landmarkWindow, width = 2L, pad = "0")
  )
  
  #### Definicao dos diretorios ####
  
  ## Criacao da estrutura de pastas
  # Criacao do diretorio base dos resultados 
  modelPath <- file.path(glue::glue("{parSys$DirDados}gpc.predictive.factory/Dados/{idModel}"))
  dir.create(modelPath, recursive = TRUE, showWarnings = FALSE)
  
  # Caminhos das pastas com resultados - EDA
  # Exploratory Data Analysis
  edaPath <- file.path(modelPath, "eda") 
  dir.create(edaPath, recursive = TRUE, showWarnings = FALSE)
  
  # Caminhos das pastas com resultados - EMA
  # Exploratory Model Analysis
  emaPath <- file.path(modelPath, "ema") 
  dir.create(emaPath, recursive = TRUE, showWarnings = FALSE)
  
  # Caminhos das pastas com resultados - _targets
  targetsPath <- file.path(modelPath, "_targets")
  dir.create(targetsPath, recursive = TRUE, showWarnings = FALSE)
  
  # Caminhos das pastas com resultados - vetiver 
  # Version, Share, Deploy, and Monitor Models
  vetiverPath <- file.path(modelPath, "vetiver_board") 
  dir.create(vetiverPath, recursive = TRUE, showWarnings = FALSE)
  
  # Caminhos das pastas com resultados - reports
  reportsPath <- file.path(modelPath, "reports")
  dir.create(reportsPath, recursive = TRUE, showWarnings = FALSE)
  
  # Caminhos das pastas com resultados - artifacts
  artifactsPath <- file.path(modelPath, "artifacts")
  dir.create(artifactsPath, recursive = TRUE, showWarnings = FALSE)
  
  # Caminhos das pastas com resultados - logs
  logsPath <- file.path(modelPath, "logs")
  dir.create(logsPath, recursive = TRUE, showWarnings = FALSE)
  
  # Caminhos das pastas com resultados - logs/telemetry
  logsTelemetryPath <- file.path(modelPath, "logs/telemetry")
  dir.create(logsTelemetryPath, recursive = TRUE, showWarnings = FALSE)
  
  # Caminhos das pastas com resultados - logs/traces
  logsTracesPath <- file.path(modelPath, "logs/traces")
  dir.create(logsTracesPath, recursive = TRUE, showWarnings = FALSE)
  
  # Caminhos das pastas com resultados - logs/registry
  logsRegistryPath <- file.path(modelPath, "logs/registry")
  dir.create(logsRegistryPath, recursive = TRUE, showWarnings = FALSE)
  
  # Script do pipeline targets
  scriptPath <- file.path(Sys.getenv("DirProjetos"), "/gpc.predictive.factory/_targets.R")
  
  # Renviron para performance/tuning
  renvironPath <- file.path(Sys.getenv("DirProjetos"), "/gpc.predictive.factory/config/.Renviron")
  
  # Profile para performance/tuning
  rprofilePath <- file.path(Sys.getenv("DirProjetos"), "/gpc.predictive.factory/config/.Rprofile")
  
  # Makevars para performance/tuning
  makevarsPath <- file.path(Sys.getenv("DirProjetos"), "/gpc.predictive.factory/config/Makevars")
  
  #### Definicao das datas ####
  
  ## Calculo das datas de treino e predicao
  # Garante o formato data no primeiro dia do mes
  dataReferencia <- DataNoPrimeiroDia(dataReferencia)

  ## Datas do target de treino (DATA_TARGET_START a DATA_TARGET_LIMIT)
  # O evento positivo e buscado em qualquer mes da janela, ate o mes da
  # DATA_REFERENCIA; a janela tem predictionHorizon meses
  dataTargetStart <- dataReferencia - months((predictionHorizon - 1L), abbreviate = FALSE)
  dataTargetLimit <- DataNoUltimoDia(dataReferencia)

  ## Datas das features de treino
  # O mes de referencia das features e o anterior ao inicio do target, o que
  # impede que informacao da janela do target entre nas features (data leakage)
  dataModelFeatures <- dataTargetStart - months(1L, abbreviate = FALSE)
  # Snapshot: ultimo dia do mes de referencia das features
  dataModelFeaturesSnapshot <- DataNoUltimoDia(dataModelFeatures)
  # Summary window: primeiro dia do mes inicial da janela de agregacao
  dataModelFeaturesSummary <- dataModelFeatures - months((summaryWindow - 1L), abbreviate = FALSE)
  # Landmark window: primeiro dia do mes inicial da janela de recencia e frequencia
  dataModelFeaturesLandmark <- dataModelFeatures - months((landmarkWindow - 1L), abbreviate = FALSE)

  ## Datas das features de predicao
  # As features de predicao terminam no mes da DATA_REFERENCIA
  dataPredictionFeatures <- dataReferencia
  dataPredictionFeaturesSnapshot <- DataNoUltimoDia(dataPredictionFeatures)
  dataPredictionFeaturesSummary <- dataPredictionFeatures - months((summaryWindow - 1L), abbreviate = FALSE)
  dataPredictionFeaturesLandmark <- dataPredictionFeatures - months((landmarkWindow - 1L), abbreviate = FALSE)

  ## Horizonte da predicao (DATA_PREDICTION_HORIZON_START a _LIMIT)
  # A predicao indica se o evento ocorre em algum dos meses seguintes a
  # DATA_REFERENCIA, ate o mes predictionHorizon
  dataPredictionHorizonStart <- dataReferencia + months(1L, abbreviate = FALSE)
  dataPredictionHorizonLimit <- DataNoUltimoDia(
    dataPredictionHorizonStart + months((predictionHorizon - 1L), abbreviate = FALSE)
  )

  ## Montagem da configuracao de execucao
  # Configuracao de execucao do modelo
  modelRunConfig <- list(
    idModel = idModel,
    descricao = glue("Modelo de predicao binaria para {targetModel}"),
    orquestrador = "gpc.predictive.factory",
    projeto_preditivo = basename(getwd()),
    configs = list(
      targetModel = targetModel,
      dataReferencia = as.character(dataReferencia),
      predictionHorizon = predictionHorizon,
      summaryWindow = summaryWindow,
      landmarkWindow = landmarkWindow
    ),
    datas = list(
      dataReferencia                 = as.character(dataReferencia),
      dataTargetStart                = as.character(dataTargetStart),
      dataTargetLimit                = as.character(dataTargetLimit),
      dataModelFeatures              = as.character(dataModelFeatures),
      dataModelFeaturesSnapshot      = as.character(dataModelFeaturesSnapshot),
      dataModelFeaturesSummary       = as.character(dataModelFeaturesSummary),
      dataModelFeaturesLandmark      = as.character(dataModelFeaturesLandmark),
      dataPredictionFeatures         = as.character(dataPredictionFeatures),
      dataPredictionFeaturesSnapshot = as.character(dataPredictionFeaturesSnapshot),
      dataPredictionFeaturesSummary  = as.character(dataPredictionFeaturesSummary),
      dataPredictionFeaturesLandmark = as.character(dataPredictionFeaturesLandmark),
      dataPredictionHorizonStart     = as.character(dataPredictionHorizonStart),
      dataPredictionHorizonLimit     = as.character(dataPredictionHorizonLimit)
    ),
    paths = list(
      modelPath = modelPath,
      edaPath = edaPath,
      targetsPath = targetsPath,
      vetiverPath = vetiverPath,
      emaPath = emaPath,
      reportsPath = reportsPath,
      artifactsPath = artifactsPath,
      logsRegistryPath = logsRegistryPath,
      logsTelemetryPath = logsTelemetryPath,
      logsTracesPath = logsTracesPath,
      scriptPath = scriptPath,
      RenvironPath = renvironPath,
      RprofilePath = rprofilePath,
      MakevarsPath = makevarsPath
    )
  )
  
  ## Gravacao da configuracao e do lock de execucao
  # Salva configuracoes
  yaml::write_yaml(
    modelRunConfig, 
    file.path(modelPath, "_PredictiveModelRunConfig.yaml")
  )
  
  # Configuracao do modelo em execucao
  Sys.setenv(
    GPC_PREDICTIVE_FACTORY_RUN_CONFIG = idModel
  )
  
  # Indica processamento em andamento
  CreateRunLock(modelPath)
  
  cli_alert_success("Definição da configuração dos parâmetros do modelo preditivo")
  
  # Retorna o caminho do modelo
  return(modelRunConfig)
}
####
## Fim
#
