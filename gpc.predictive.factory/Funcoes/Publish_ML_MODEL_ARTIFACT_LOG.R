#' @title Publicar os Artefatos de Log da Execução
#'
#' @usage
#' Publish_ML_MODEL_ARTIFACT_LOG(modelRunConfig, modelRegistry = 0L)
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Grava em `im.ML_MODEL_ARTIFACT` os cinco artefatos de auditoria da execução:
#' ambiente, manifesto do pipeline, metadados dos nodes, progresso e telemetria de
#' hardware. É chamada por `RunPipeline()` após o término do `tar_make()`, quando o
#' store do `targets` e os arquivos de telemetria estão completos.
#'
#' @details
#' | Tipo de artefato | Fonte |
#' |---|---|
#' | `LOG_PIPELINE_ENVIRONMENT` | node `pipelineBegin` (`targets::tar_read()`): `platform` e `packages` de `sessioninfo` no nível superior, demais campos opcionais, sem as variáveis de ambiente |
#' | `LOG_PIPELINE_MANIFEST` | `targets::tar_manifest()` do script `_targets.R` |
#' | `LOG_PIPELINE_METADATA` | `targets::tar_meta()` do store |
#' | `LOG_PIPELINE_PROGRESS` | `targets::tar_progress()` do store |
#' | `LOG_NODE_RUN_TELEMETRY` | arquivos do `autometric` em `logs/telemetry`, em `metrics$nodes`, com `timestamp` da publicação |
#'
#' As variáveis de ambiente do processo (`Environment` em `pipelineBegin`) não são
#' publicadas, pois podem conter credenciais. O ambiente publicado inclui usuário,
#' processos, memória, limite de threads, `lscpu` e informações de sessão.
#'
#' A telemetria é registrada por `LogNodeRunTelemetry()` em um arquivo por node; os
#' arquivos são lidos por `autometric::log_read()` e empilhados.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(Publish_ML_MODEL_ARTIFACT_LOG, prefix = "##", code = FALSE,
#'   narrow = TRUE), "Publish_ML_MODEL_ARTIFACT_LOG_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(Publish_ML_MODEL_ARTIFACT_LOG, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "Publish_ML_MODEL_ARTIFACT_LOG_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.2.0 do projeto, em estágio homologado.
#'
#' @section Efeitos Colaterais:
#' - substitui até cinco linhas em `im.ML_MODEL_ARTIFACT`.
#'
#' @param modelRunConfig Lista devolvida por `ConfigurePredictiveModelRun()`, com os
#'   caminhos do store, do script e dos logs.
#' @param modelRegistry Inteiro com o identificador provisório do modelo (padrão: `0L`).
#'
#' @returns Vetor de caracteres, invisível, com os tipos de artefato gravados.
#'
#' @family Publicação do Modelo
#'
#' @seealso \code{\link{RunPipeline}}, \code{\link{LogNodeRun}},
#'   \code{\link{InsertModelArtifact}}
#'
#' @references
#' Landau, W. M. (2021). The targets R package: a dynamic Make-like function-oriented
#' pipeline toolkit for reproducibility and high-performance computing. Journal of
#' Open Source Software, 6(57), 2959.
#' \url{https://doi.org/10.21105/joss.02959}
#'
#' autometric: Background Resource Logging. R package.
#' \url{https://wlandau.github.io/autometric/}
#'
#' @examples
#' \dontrun{
#' Publish_ML_MODEL_ARTIFACT_LOG(modelRunConfig = modelRunConfig)
#' }
#'
#' @importFrom autometric log_read
#' @importFrom jsonlite toJSON
#' @importFrom purrr walk
#' @importFrom targets tar_manifest tar_meta tar_progress tar_read
#'
#' @export
Publish_ML_MODEL_ARTIFACT_LOG <- function(modelRunConfig, modelRegistry = 0L){
  ## Fontes dos logs
  # Store e script do targets
  storePath <- modelRunConfig$paths$modelPath
  scriptPath <- modelRunConfig$paths$scriptPath
  # Ambiente da execucao sem as variaveis de ambiente
  ambiente <- targets::tar_read(pipelineBegin, store = storePath)
  ambiente$Environment <- NULL
  # Plataforma e pacotes no nivel superior, conforme o contrato
  ambiente <- c(
    list(
      platform = unclass(ambiente$SessionInfo$platform),
      packages = as.data.frame(ambiente$SessionInfo$packages)
    ),
    ambiente[setdiff(names(ambiente), c("SessionInfo", "PlatformInfo"))]
  )
  # Telemetria de hardware de todos os nodes; arquivos vazios (worker encerrado antes da
  # primeira amostra) sao ignorados, pois log_read() falha sem linhas
  arquivosTelemetria <- list.files(modelRunConfig$paths$logsTelemetryPath, full.names = TRUE)
  arquivosTelemetria <- arquivosTelemetria[file.size(arquivosTelemetria) > 0]
  telemetria <- list(
    timestamp = sub("(\\d{2})(\\d{2})$", "\\1:\\2", format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")),
    metrics = list(nodes = do.call(rbind, lapply(arquivosTelemetria, autometric::log_read)))
  )

  ## Definicao dos artefatos
  # Tipo, node e conteudo de cada log
  artefatos <- list(
    list(objeto = "LOG_PIPELINE_ENVIRONMENT", conteudo = ambiente),
    list(objeto = "LOG_PIPELINE_MANIFEST", conteudo = targets::tar_manifest(script = scriptPath)),
    list(objeto = "LOG_PIPELINE_METADATA", conteudo = targets::tar_meta(store = storePath)),
    list(objeto = "LOG_PIPELINE_PROGRESS", conteudo = targets::tar_progress(store = storePath)),
    list(objeto = "LOG_NODE_RUN_TELEMETRY", conteudo = telemetria)
  )

  ## Gravacao
  # Grava cada log como documento JSON
  purrr::walk(artefatos, function(artefato){
    InsertModelArtifact(
      modelRegistry = modelRegistry,
      artifactObject = artefato$objeto,
      nodeName = tolower(artefato$objeto),
      content = jsonlite::toJSON(
        artefato$conteudo, auto_unbox = TRUE, digits = NA, force = TRUE,
        dataframe = "rows", null = "null", na = "null"
      ),
      pacotes = c("targets", "autometric", "sessioninfo")
    )
  })

  ## Retorno
  # Retorna os tipos de artefato gravados
  return(invisible(vapply(artefatos, `[[`, character(1L), "objeto")))
}
####
## Fim
#
