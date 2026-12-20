#' @title Publicar os Artefatos do Modelo Preditivo
#'
#' @usage
#' Publish_ML_MODEL_ARTIFACT(
#'   modelRegistry,
#'   hyperParams,
#'   fileModel,
#'   performanceMetrics,
#'   selectFeaturesFilter,
#'   featureImportance,
#'   vetiverModelCard,
#'   pointblankAgent,
#'   pointblankInformant
#' )
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Grava em `im.ML_MODEL_ARTIFACT` os oito artefatos do modelo produzidos no
#' pipeline: o histórico do hyperparameter tuning, o modelo ajustado, as métricas de
#' desempenho no holdout, o filtro da feature selection, a importância das features, o
#' model card e os dois relatórios do pointblank.
#'
#' @details
#' Cada artefato corresponde a um tipo cadastrado em `ML_LIBRARY_ARTIFACT`, com seu
#' contrato no meta-contrato da Predictive Factory:
#'
#' | Tipo de artefato | Node de origem | Conteúdo | Coluna |
#' |---|---|---|---|
#' | `TUNE_MODEL_XGBOOST_BINARY_LOGISTIC` | `hyperParams` | candidatos avaliados e melhor candidato, na escala do XGBoost | `CONTENT_JSON` |
#' | `FIT_MODEL_XGBOOST_BINARY_LOGISTIC` | `fileModel` | bytes UTF-8 do modelo XGBoost em JSON, extraídos do `.zip`; a compressão fica com o SecureFile do Oracle | `CONTENT_RAW_COMPRESS` |
#' | `EVALUATE_MODEL_PERFORMANCE_BINARY` | `performanceMetrics` | limiar e métricas com o método de `ML_LIBRARY_METHOD` | `CONTENT_JSON` |
#' | `SELECT_FEATURES_FILTER` | `selectFeaturesFilter` | listas de features, filtros e SQL de projeção | `CONTENT_JSON` |
#' | `EVALUATE_MODEL_FEATURE_IMPORTANCE_XGBOOST` | `featureImportance` | gain, cover e frequency de cada feature | `CONTENT_JSON` |
#' | `VETIVER_MODEL_CARD` | `vetiverModelCard` | bytes do model card em PDF | `CONTENT_RAW` |
#' | `POINTBLANK_VALID_I` | `pointblankAgent` | relatório de conformidade da feature store em HTML | `CONTENT_TEXT` |
#' | `POINTBLANK_INFO` | `pointblankInformant` | dicionário da feature store em HTML | `CONTENT_TEXT` |
#'
#' O histórico do tuning é a fonte da view
#' `VW_ML_MODEL_ARTIFACT_TUNE_MODEL_XGBOOST_BINARY_LOGISTIC`, lida por
#' `TuneModelInitialGrid()` nas execuções seguintes do mesmo contexto. O filtro da
#' feature selection é reaplicado na predição por `PredictModelData()`.
#'
#' A gravação de cada instância é feita por `InsertModelArtifact()`, que monta os
#' metadados de integridade, linhagem e proveniência.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(Publish_ML_MODEL_ARTIFACT, prefix = "##", code = FALSE,
#'   narrow = TRUE), "Publish_ML_MODEL_ARTIFACT_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(Publish_ML_MODEL_ARTIFACT, max_depth = 2,
#'   show_imports = "packages", lines = FALSE), "Publish_ML_MODEL_ARTIFACT_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto e revista na versão 0.2.0 (gravação em
#' `im`, filtro da feature selection com SQL de projeção, importância das features, model
#' card e relatórios do pointblank), em estágio homologado.
#'
#' @section Efeitos Colaterais:
#' - substitui oito linhas em `im.ML_MODEL_ARTIFACT`.
#'
#' @param modelRegistry Inteiro com o identificador provisório do modelo.
#' @param hyperParams Lista devolvida por `TuneModel()`, com `candidates` e `best`.
#' @param fileModel Caminho do arquivo compactado do modelo, devolvido por `FitModel()`.
#' @param performanceMetrics Data frame com `METRIC` e `ESTIMATE`, devolvido por
#'   `EvaluateModel()`.
#' @param selectFeaturesFilter Lista devolvida por `SelectFeatures()`.
#' @param featureImportance Data frame devolvido por
#'   `EvaluateModelFeatureImportanceXGBoost()`.
#' @param vetiverModelCard Caminho do PDF devolvido por `PublishVetiverModelCard()`.
#' @param pointblankAgent Caminho do HTML devolvido por `PublishPointblankAgent()`.
#' @param pointblankInformant Caminho do HTML devolvido por
#'   `PublishPointblankInformant()`.
#'
#' @returns Vetor de caracteres, invisível, com os tipos de artefato gravados.
#'
#' @family Publicação do Modelo
#'
#' @seealso \code{\link{InsertModelArtifact}}, \code{\link{TuneModelInitialGrid}},
#'   \code{\link{PredictModelData}}
#'
#' @references
#' Chen, T., & Guestrin, C. (2016). XGBoost: A Scalable Tree Boosting System.
#' Proceedings of the 22nd ACM SIGKDD, 785-794.
#' \url{https://doi.org/10.1145/2939672.2939785}
#'
#' ISO/IEC 23053:2022. Framework for Artificial Intelligence (AI) Systems Using
#' Machine Learning (ML).
#' \url{https://www.iso.org/standard/74438.html}
#'
#' @examples
#' \dontrun{
#' Publish_ML_MODEL_ARTIFACT(
#'   modelRegistry = 0L,
#'   hyperParams = hyperParams,
#'   fileModel = fileModel,
#'   performanceMetrics = performanceMetrics,
#'   selectFeaturesFilter = selectFeaturesFilter,
#'   featureImportance = featureImportance,
#'   vetiverModelCard = vetiverModelCard,
#'   pointblankAgent = pointblankAgent,
#'   pointblankInformant = pointblankInformant
#' )
#' }
#'
#' @importFrom jsonlite toJSON
#' @importFrom purrr walk
#' @importFrom targets tar_meta
#' @importFrom tidyselect all_of
#'
#' @export
Publish_ML_MODEL_ARTIFACT <- function(
    modelRegistry,
    hyperParams,
    fileModel,
    performanceMetrics,
    selectFeaturesFilter,
    featureImportance,
    vetiverModelCard,
    pointblankAgent,
    pointblankInformant
){
  ## Metricas de desempenho
  # Associacao das metricas aos metodos de ML_LIBRARY_METHOD
  mapaMetricas <- tibble::tibble(
    METRIC = c("pr_auc", "roc_auc", "sens", "spec", "accuracy"),
    id_ml_library_method = 2:6,
    metric_description = c("PR_AUC", "ROC_AUC", "SENSITIVITY", "SPECIFICITY", "ACCURACY")
  )
  # Associa as metricas calculadas aos metodos de ML_LIBRARY_METHOD e monta o conteudo
  # do artefato de desempenho
  metricasContrato <- merge(mapaMetricas, performanceMetrics, by = "METRIC")
  conteudoDesempenho <- list(
    threshold = GetOption("predy_positive_class_threshold"),
    metrics = tibble::tibble(
      id_ml_library_method = metricasContrato$id_ml_library_method,
      metric_description = metricasContrato$metric_description,
      metric_value = as.numeric(metricasContrato$ESTIMATE)
    )
  )

  ## Definicao dos artefatos
  # Tipo, node, conteudo e pacotes de cada artefato
  artefatos <- list(
    list(
      objeto = "TUNE_MODEL_XGBOOST_BINARY_LOGISTIC", node = "hyperParams",
      conteudo = jsonlite::toJSON(
        list(candidates = hyperParams$candidates, best = as.list(hyperParams$best)),
        auto_unbox = TRUE, digits = NA, dataframe = "rows"
      ),
      pacotes = c("targets", "rBayesianOptimization", "xgboost")
    ),
    list(
      objeto = "FIT_MODEL_XGBOOST_BINARY_LOGISTIC", node = "fileModel",
      conteudo = ReadZipEntryRaw(fileModel),
      pacotes = c("targets", "xgboost")
    ),
    list(
      objeto = "EVALUATE_MODEL_PERFORMANCE_BINARY", node = "performanceMetrics",
      conteudo = jsonlite::toJSON(conteudoDesempenho, auto_unbox = TRUE, digits = NA),
      pacotes = c("targets", "yardstick", "xgboost")
    ),
    list(
      objeto = "SELECT_FEATURES_FILTER", node = "selectFeaturesFilter",
      conteudo = jsonlite::toJSON(selectFeaturesFilter, auto_unbox = TRUE, digits = NA, na = "null"),
      pacotes = c("targets", "duckdb", "sbyops")
    ),
    list(
      objeto = "EVALUATE_MODEL_FEATURE_IMPORTANCE_XGBOOST", node = "featureImportance",
      conteudo = jsonlite::toJSON(featureImportance, digits = NA, dataframe = "rows"),
      pacotes = c("targets", "xgboost")
    ),
    list(
      objeto = "VETIVER_MODEL_CARD", node = "vetiverModelCard",
      conteudo = readBin(con = vetiverModelCard, what = "raw", n = file.info(vetiverModelCard)$size),
      pacotes = c("targets", "vetiver", "pins", "rmarkdown")
    ),
    list(
      objeto = "POINTBLANK_VALID_I", node = "pointblankAgent",
      conteudo = paste(readLines(pointblankAgent, encoding = "UTF-8", warn = FALSE), collapse = "\n"),
      pacotes = c("targets", "pointblank", "duckdb")
    ),
    list(
      objeto = "POINTBLANK_INFO", node = "pointblankInformant",
      conteudo = paste(readLines(pointblankInformant, encoding = "UTF-8", warn = FALSE), collapse = "\n"),
      pacotes = c("targets", "pointblank", "duckdb")
    )
  )

  ## Gravacao
  # Grava cada artefato com seus metadados
  purrr::walk(artefatos, function(artefato){
    # Duracao do node nos metadados do targets
    duracao <- try(
      expr = targets::tar_meta(names = tidyselect::all_of(artefato$node), fields = "seconds")$seconds,
      silent = TRUE
    )
    if(inherits(duracao, "try-error") || length(duracao) == 0L || is.na(duracao[1L])){
      duracao <- 0
    }
    # Instancia do artefato
    InsertModelArtifact(
      modelRegistry = modelRegistry,
      artifactObject = artefato$objeto,
      nodeName = tolower(gsub("([a-z0-9])([A-Z])", "\\1_\\2", artefato$node)),
      content = artefato$conteudo,
      pacotes = artefato$pacotes,
      durationSeconds = as.numeric(duracao[1L])
    )
  })

  ## Retorno
  # Retorna os tipos de artefato gravados
  return(invisible(vapply(artefatos, `[[`, character(1L), "objeto")))
}
####
## Fim
#
