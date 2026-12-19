#' @title Redirecionar a Saída do Console de um Node para Arquivo
#'
#' @usage
#' LogNodeRunTraces(logsTracesPath, targetName, sufixoTempo, isWorker)
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Abre o arquivo de trace `{targetName}_{sufixoTempo}.log` e redireciona para ele a saída
#' padrão e as mensagens do processo que executa o target.
#'
#' @details
#' A saída padrão é redirecionada com `sink(split = !isWorker)`: no processo principal, a
#' saída também continua no console; nos workers, vai apenas para o arquivo. As mensagens
#' (`type = "message"`) vão apenas para o arquivo. O encerramento dos dois `sink()` e da
#' conexão é feito no `on.exit()` de `LogNodeRun()`.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(LogNodeRunTraces, prefix = "##", code = FALSE,
#'   narrow = TRUE), "LogNodeRunTraces_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(LogNodeRunTraces,
#'   max_depth = 2, show_imports = "packages", lines = FALSE),
#'   "LogNodeRunTraces_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto, em estágio homologado.
#'
#' @section Efeitos Colaterais:
#' - cria o arquivo de trace e abre uma conexão de escrita;
#' - altera os destinos de saída e de mensagens da sessão até o encerramento.
#'
#' @param logsTracesPath Caminho da pasta de traces.
#' @param targetName Nome do node, usado no nome do arquivo.
#' @param sufixoTempo Texto `AAAAMMDD_HHMMSS` que identifica a execução.
#' @param isWorker Lógico de comprimento 1: `TRUE` quando o processo é um worker.
#'
#' @returns Conexão de arquivo aberta, que deve ser fechada por quem chamou a função.
#'
#' @family Registro de Execução
#'
#' @seealso \code{\link{LogNodeRun}}, \code{\link[base]{sink}}
#'
#' @references
#' R Core Team. sink: Send R Output to a File.
#' \url{https://stat.ethz.ch/R-manual/R-devel/library/base/html/sink.html}
#'
#' @examples
#' \dontrun{
#' conexaoTrace <- LogNodeRunTraces(
#'   logsTracesPath = tempdir(),
#'   targetName = "exemplo",
#'   sufixoTempo = format(Sys.time(), "%Y%m%d_%H%M%S"),
#'   isWorker = FALSE
#' )
#' message("registrado no trace")
#' sink(type = "message"); sink(); close(conexaoTrace)
#' }
#'
#' @export
LogNodeRunTraces <- function(
    logsTracesPath, 
    targetName, 
    sufixoTempo, 
    isWorker
){
  
  ## Definicao do arquivo de trace
  arquivoTrace <- file.path(logsTracesPath, paste0(targetName, "_", sufixoTempo, ".log"))
  
  ## Abertura da conexao e redirecionamento
  # Abre a conexao em modo de escrita de texto
  conexaoTrace <- file(arquivoTrace, open = "wt")
  
  # Se for worker, o split=FALSE evita trafego desnecessario na rede do Oracle Linux.
  # Se for o processo principal, o split=TRUE mostra no seu RStudio ao mesmo tempo.
  sink(conexaoTrace, split = !isWorker)
  sink(conexaoTrace, type = "message")
  
  return(conexaoTrace)
}
####
## Fim
# 
