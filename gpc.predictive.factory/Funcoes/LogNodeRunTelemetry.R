#' @title Iniciar a Telemetria de Hardware de um Node
#'
#' @usage
#' LogNodeRunTelemetry(logsTelemetryPath, targetName, sufixoTempo, workerPid)
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Inicia o registro de uso de recursos do processo que executa o node, com leitura a
#' cada segundo, no arquivo `{targetName}_{sufixoTempo}.log`.
#'
#' @details
#' O registro usa `autometric::log_start()`, que grava em segundo plano as métricas do
#' processo identificado por `workerPid`. O processo é rotulado com o nome do node
#' (`pids = setNames(workerPid, targetName)`), de modo que a coluna `name` de
#' `autometric::log_read()` identifica o node quando os arquivos de todos os nodes são
#' empilhados. Como o autometric mantém um único registro por processo, a função
#' encerra antes qualquer registro ainda ativo com `autometric::log_stop()`. O
#' encerramento normal é feito por `autometric::log_stop()` no `on.exit()` de
#' `LogNodeRun()`. Quando o pacote autometric não está instalado, a função não executa
#' nenhuma ação.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(LogNodeRunTelemetry, prefix = "##", code = FALSE,
#'   narrow = TRUE), "LogNodeRunTelemetry_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(LogNodeRunTelemetry,
#'   max_depth = 2, show_imports = "packages", lines = FALSE),
#'   "LogNodeRunTelemetry_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto, em estágio homologado.
#'
#' @section Efeitos Colaterais:
#' - inicia um processo de registro em segundo plano e cria o arquivo de telemetria.
#'
#' @param logsTelemetryPath Caminho da pasta de telemetria.
#' @param targetName Nome do node, usado no nome do arquivo e como rótulo do processo.
#' @param sufixoTempo Texto `AAAAMMDD_HHMMSS` que identifica a execução.
#' @param workerPid PID do processo monitorado.
#'
#' @returns `NULL` invisível.
#'
#' @family Registro de Execução
#'
#' @seealso \code{\link{LogNodeRun}}, \code{\link[autometric]{log_start}}
#'
#' @references
#' autometric: Background Resource Logging.
#' \url{https://wlandau.github.io/autometric/}
#'
#' @examples
#' \dontrun{
#' LogNodeRunTelemetry(
#'   logsTelemetryPath = tempdir(),
#'   targetName = "exemplo",
#'   sufixoTempo = format(Sys.time(), "%Y%m%d_%H%M%S"),
#'   workerPid = Sys.getpid()
#' )
#' autometric::log_stop()
#' }
#'
#' @importFrom autometric log_start log_stop
#'
#' @export
LogNodeRunTelemetry <- function(
    logsTelemetryPath,
    targetName, 
    sufixoTempo, 
    workerPid
){
  
  ## Definicao do arquivo de telemetria
  arquivoTelemetry <- file.path(logsTelemetryPath, paste0(targetName, "_", sufixoTempo, ".log"))
  
  ## Inicio do registro de recursos
  # Verifica se o autometric esta instalado antes de tentar iniciar
  if(requireNamespace("autometric", quietly = TRUE)){
    # Encerra um registro anterior ainda ativo (o autometric admite um por processo)
    autometric::log_stop()
    # Rotula o processo com o nome do node para identifica-lo na leitura dos logs
    autometric::log_start(
      path = arquivoTelemetry, 
      seconds = 1L, # Le o hardware a cada 1 segundo (baixo impacto na performance)
      pids = stats::setNames(workerPid, targetName)
    )
  }
  
  # Retorno invisivel (funcao chamada pelo efeito colateral)
  return(invisible(NULL))
}
####
## Fim
# 
