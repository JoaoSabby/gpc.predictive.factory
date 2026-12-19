#' @title Construir o Pipeline de Finalização
#'
#' @usage
#' BuildPipelineFinish()
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Cria o node `pipelineFinish`, que registra o horário de término e a memória usada ao
#' final da execução do pipeline.
#'
#' @details
#' O node usa `tar_cue(mode = "always")` e executa em toda chamada de `tar_make()`. Ele
#' depende dos nodes finais da publicação (`publishTarget`, `publishArtifacts` e
#' `publishPrediction`), de modo que o horário de término é registrado somente depois que
#' todos os resultados da execução foram gravados em `im`.
#'
#' @section Nodes do Pipeline:
#' +------------------+---------------------------------------------------------------+
#' | Node             | Descrição, comando e dependências                             |
#' +==================+===============================================================+
#' | `pipelineFinish` | Final do pipeline preditivo. Comando: `list(Final, UsedRAM)`. |
#' |                  | Depende de: `publishTarget`, `publishArtifacts`,              |
#' |                  | `publishPrediction`.                                          |
#' +------------------+---------------------------------------------------------------+
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(BuildPipelineFinish, max_depth = 2,
#'   show_imports = "packages", lines = FALSE), "BuildPipelineFinish_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto, em estágio homologado.
#'
#' @section Efeitos Colaterais:
#' - escreve no console a etapa de progresso do pipeline.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(BuildPipelineFinish, prefix = "##", code = FALSE, narrow = TRUE),
#'   "BuildPipelineFinish_fluxo")`
#'
#' @returns Lista com um objeto `tar_target` (`pipelineFinish`).
#'
#' @family Construção do Pipeline
#'
#' @seealso \code{\link{BuildPipeline}}, \code{\link{BuildPipelineBegin}},
#'   \code{\link[lobstr]{mem_used}}
#'
#' @references
#' The targets R Package User Manual.
#' \url{https://books.ropensci.org/targets/}
#'
#' @examples
#' \dontrun{
#' listPipelineFinish <- BuildPipelineFinish()
#' }
#'
#' @importFrom lobstr mem_used
#' @importFrom targets tar_cue tar_target
#'
#' @export
BuildPipelineFinish <- function(){
  
  ## Construcao do node de finalizacao
  # Constroi pipeline
  listPipelineFinish <- list(  
    tar_target(
      description = "Final do pipeline preditivo",
      name = pipelineFinish,
      command = {
        # Dependencias: o termino e registrado depois da publicacao
        publishTarget
        publishArtifacts
        publishPrediction
        list(
          Final = Sys.time(),
          UsedRAM = lobstr::mem_used()
        )
      },
      packages = character(),
      cue = tar_cue(
        mode = "always"
      )
    )
  )
  
  ## Exibicao da etapa de progresso
  # Mensagem padronizada
  ShowPipelineBuildMessage("finalizacao do processo de modelagem preditiva")
  
  ## Retorno da lista de nodes
  # Retorna list pipeline
  return(listPipelineFinish)
}
####
## Fim
# 
