#' @title Verificar a Existência do Modelo Preditivo no Registro
#'
#' @usage
#' CheckPredictiveModelExists(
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
#' Consulta a tabela `ML_MODEL_REGISTRY` para saber se já existe modelo preditivo
#' registrado para a combinação de alvo, data de referência, horizonte e janelas. Quando o
#' modelo existe, exibe no console um resumo com a chave de identificação e as tabelas em
#' que os resultados podem ser consultados.
#'
#' @details
#' A consulta é traduzida para SQL por `dbplyr` e executada no banco Oracle. A chave de
#' busca mapeia os argumentos para as colunas do registro:
#'
#' +---------------------+-------------------------------+
#' | Argumento           | Coluna de `ML_MODEL_REGISTRY` |
#' +=====================+===============================+
#' | `dataReferencia`    | `DATA_REFERENCIA`             |
#' +---------------------+-------------------------------+
#' | `landmarkWindow`    | `LANDMARK_WINDOW`             |
#' +---------------------+-------------------------------+
#' | `summaryWindow`     | `SUMMARY_WINDOW`              |
#' +---------------------+-------------------------------+
#' | `predictionHorizon` | `PREDICTION_HORIZON`          |
#' +---------------------+-------------------------------+
#' | `targetModel`       | `TARGET_MODEL`                |
#' +---------------------+-------------------------------+
#'
#' A existência é avaliada por `DbExists()`, sem trazer as linhas para a memória do R.
#' Quando o modelo não existe, a função retorna imediatamente, sem mensagens.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(CheckPredictiveModelExists, prefix = "##", code = FALSE,
#'   narrow = TRUE), "CheckPredictiveModelExists_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(CheckPredictiveModelExists,
#'   max_depth = 2, show_imports = "packages", lines = FALSE),
#'   "CheckPredictiveModelExists_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto, em estágio homologado.
#'
#' @section Efeitos Colaterais:
#' - abre ou reutiliza a conexão com o banco Oracle por meio de `Db()`;
#' - quando o modelo existe, escreve no console o status do pipeline, a chave de
#'   identificação e as tabelas `ML_MODEL_PREDICTION` e
#'   `VW_ML_MODEL_ARTIFACT_EVALUATE_MODEL_PERFORMANCE_BINARY`.
#'
#' @param targetModel Vetor de caracteres de comprimento 1 com o nome do alvo de predição,
#'   já em maiúsculas.
#' @param dataReferencia Data de referência da execução (`Date` ou texto `"AAAA-MM-DD"`),
#'   comparada com `DATA_REFERENCIA`.
#' @param predictionHorizon Inteiro com o número de meses de projeção, comparado com
#'   `PREDICTION_HORIZON`.
#' @param summaryWindow Inteiro com o número de meses de sumarização, comparado com
#'   `SUMMARY_WINDOW`.
#' @param landmarkWindow Inteiro com o número de meses de profundidade histórica,
#'   comparado com `LANDMARK_WINDOW`.
#'
#' @returns Vetor lógico de comprimento 1: `TRUE` quando o modelo já está registrado e
#'   `FALSE` caso contrário. O valor é retornado de forma visível.
#'
#' @family Orquestração do Pipeline
#'
#' @seealso \code{\link{RunPipeline}}, \code{\link[dbplyr]{dbplyr-package}}
#'
#' @references
#' dbplyr: A dplyr back end for databases.
#' \url{https://dbplyr.tidyverse.org/}
#'
#' cli: Helpers for Developing Command Line Interfaces.
#' \url{https://cli.r-lib.org/}
#'
#' @examples
#' \dontrun{
#' # Pré-condição: ambiente carregado por _Setup.R e conexão Oracle disponível
#' existeModelo <- CheckPredictiveModelExists(
#'   targetModel = "OF_INFLOW_AUTHORISED",
#'   dataReferencia = as.Date("2026-01-01"),
#'   predictionHorizon = 3L,
#'   summaryWindow = 6L,
#'   landmarkWindow = 36L
#' )
#' }
#'
#' @importFrom cli cli_text cli_rule cli_alert_success cli_h3 cli_bullets
#' @importFrom dplyr inner_join select filter
#'
#' @export
CheckPredictiveModelExists <- function(
    targetModel, 
    dataReferencia, 
    predictionHorizon, 
    summaryWindow, 
    landmarkWindow
){
  
  ## Consulta ao registro de modelos
  # Verifica se o modelo ja foi criado (existe)
  existsPredictiveModel <- Db("ML_MODEL_REGISTRY", exibirTabela = FALSE) |>
    inner_join(
      Db("ML_FEATURE_GENERATION", exibirTabela = FALSE) |>
        select(ID_ML_FEATURE_GENERATION, LANDMARK_WINDOW, SUMMARY_WINDOW),
      by = "ID_ML_FEATURE_GENERATION"
    ) |>
    filter(
      DATA_REFERENCIA    == dataReferencia,    # Nesta data de referencia
      LANDMARK_WINDOW    == landmarkWindow,    # para essa landmark window (ex. 36 meses)
      SUMMARY_WINDOW     == summaryWindow,     # com essa summary window (ex. 6 meses)
      PREDICTION_HORIZON == predictionHorizon, # com horizonte preditivo de ate n meses (ex. 3 meses)
      TARGET_MODEL       == targetModel        # com esse nome de target (ex. OF_INFLOW_AUTHORISED)
    ) |>
    DbExists()
  
  ## Retorno quando o modelo nao existe
  # Se NAO tem modelo preditivo 
  if(!existsPredictiveModel){
    return(existsPredictiveModel)
  }
  
  ## Exibicao do status do modelo existente
  # Espacamento visual inicial
  cli_text("")
  
  # Espacamento visual inicial no console
  cli_text("")
  
  # Cabecalho de Sucesso com o icone de caixa de arquivo de banco de dados
  cli_rule(
    left = "{.col_green {.strong STATUS DO PIPELINE: CONCLUIDO} 📦}"
  )
  
  # Alerta de sucesso com o icone de "tick" verde nativo do cli
  cli_alert_success("O modelo preditivo ja foi processado e esta pronto para consumo {col_green(symbol$tick)}")
  cli_text("")
  
  # Bloco de Metadados utilizando a identidade visual de "check"
  cli_h3("Chave de Identificacao (Metadados)")
  cli_bullets(c(
    "v" = "Alvo (Target): {.val {targetModel}}",
    "v" = "Data de Referencia: {.val {dataReferencia}}",
    "v" = "Horizonte Preditivo: {.val {predictionHorizon}} meses",
    "v" = "Summary window: {.val {summaryWindow}} meses",
    "v" = "Landmark window: {.val {landmarkWindow}} meses"
  ))
  
  # Linha em branco entre os blocos do console
  cli_text("")
  
  # Bloco de Persistencia com o icone de banco de dados
  cli_h3("🔗  Rastreabilidade no Banco de Dados Oracle")
  cli_bullets(c(
    "*" = "Predicoes consolidadas em: {.field ML_MODEL_PREDICTION}",
    "*" = "Metricas de desempenho em: {.field VW_ML_MODEL_ARTIFACT_EVALUATE_MODEL_PERFORMANCE_BINARY}"
  ))
  
  # Retorna se encontrou o modelo preditivo
  return(existsPredictiveModel)
}
####
## Fim 
#
