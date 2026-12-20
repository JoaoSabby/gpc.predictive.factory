#' @title Garantir a Execução Exclusiva da Predictive Factory
#'
#' @usage
#' CreatePipelineLock(descricao)
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Cria o arquivo `predictive_factory.lock` na pasta `gpc.predictive.factory`, que marca
#' uma execução em andamento, ou interrompe a chamada quando o arquivo já existe.
#'
#' @details
#' Somente uma learning task, ou uma exclusão de modelo, pode usar a Predictive Factory
#' por vez, pois o catálogo `im` é compartilhado. O arquivo de lock registra a
#' descrição da execução, o PID do processo do R e a hora de início. Quando já existe, a
#' função interrompe a chamada com uma mensagem que mostra o conteúdo do lock e o caminho
#' do arquivo.
#'
#' A remoção cabe a quem chamou, com `on.exit(unlink(arquivoLock), add = TRUE)`, para
#' que o lock seja liberado com sucesso ou com erro. Se o processo do R for encerrado à
#' força, o arquivo permanece e deve ser removido manualmente.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(CreatePipelineLock, prefix = "##", code = FALSE,
#'   narrow = TRUE), "CreatePipelineLock_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(CreatePipelineLock, max_depth = 2,
#'   show_imports = "packages", lines = FALSE), "CreatePipelineLock_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.2.0 do projeto, em estágio homologado.
#'
#' @section Efeitos Colaterais:
#' - cria o arquivo `predictive_factory.lock`.
#'
#' @param descricao Vetor de caracteres com as linhas que identificam a execução (por
#'   exemplo, o target e a data de referência).
#'
#' @returns Caminho do arquivo de lock, invisível.
#'
#' @family Fluxo de Dados
#'
#' @seealso \code{\link{RunPipeline}}, \code{\link{DeleteModelRun}}
#'
#' @references
#' R Core Team. file.exists, writeLines e unlink: manipulação de arquivos no R base.
#' \url{https://stat.ethz.ch/R-manual/R-devel/library/base/html/files.html}
#'
#' @examples
#' \dontrun{
#' arquivoLock <- CreatePipelineLock(c("targetModel: OF_INFLOW_AUTHORISED"))
#' on.exit(unlink(arquivoLock), add = TRUE)
#' }
#'
#' @export
CreatePipelineLock <- function(descricao){
  ## Arquivo de lock comum a todas as learning tasks
  # Pasta da Predictive Factory
  arquivoLock <- file.path(Sys.getenv("DirProjetos"), "gpc.predictive.factory", "predictive_factory.lock")

  ## Execucao em andamento
  # Interrompe se outra execucao estiver ativa
  if(file.exists(arquivoLock)){
    stop(
      "Outra execucao da Predictive Factory esta em andamento:\n",
      paste(readLines(arquivoLock, warn = FALSE), collapse = "\n"),
      "\nSe nenhuma execucao estiver ativa, remova o arquivo ", arquivoLock,
      call. = FALSE
    )
  }

  ## Registro da execucao
  # Descricao, processo e inicio
  writeLines(
    text = c(
      descricao,
      paste("pid:", Sys.getpid()),
      paste("inicio:", stringi::stri_datetime_format(Sys.time(), "yyyy-MM-dd HH:mm:ss"))
    ),
    con = arquivoLock
  )

  ## Retorno
  # Caminho do lock, para a remocao por quem chamou
  return(invisible(arquivoLock))
}
####
## Fim
#
