#' @title Inicializar a Execução de um Node
#'
#' @usage
#' InitializeNodeRun()
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Prepara o processo antes da execução de cada node do pipeline, encerrando todas as
#' conexões de banco de dados abertas.
#'
#' @details
#' `BuildPipeline()` registra esta função com `tarchetypes::tar_hook_before()` em todos os
#' targets. Como os nodes podem executar em workers `crew` que reaproveitam processos, a
#' desconexão prévia evita o uso de conexões herdadas de nodes anteriores, inválidas ou
#' ligadas a outro contexto.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(InitializeNodeRun, prefix = "##", code = FALSE,
#'   narrow = TRUE), "InitializeNodeRun_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(InitializeNodeRun, max_depth = 2,
#'   show_imports = "packages", lines = FALSE), "InitializeNodeRun_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto, em estágio homologado.
#'
#' @section Efeitos Colaterais:
#' - fecha todas as conexões de banco de dados abertas no processo, por meio de
#'   `DbDisconnectAll()`.
#'
#' @returns `NULL` invisível.
#'
#' @family Orquestração do Pipeline
#'
#' @seealso \code{\link{TerminateNodeRun}}, \code{\link{BuildPipeline}},
#'   \code{\link[tarchetypes]{tar_hook_before}}
#'
#' @references
#' tarchetypes: Archetypes for Targets.
#' \url{https://docs.ropensci.org/tarchetypes/}
#'
#' DBI: R Database Interface.
#' \url{https://dbi.r-dbi.org/}
#'
#' @examples
#' \dontrun{
#' InitializeNodeRun()
#' }
#'
#' @export
InitializeNodeRun <- function(){
  
  ## Encerramento das conexoes de banco de dados
  DbDisconnectAll()
  
  ## Retorno invisivel
  # Funcao sem retorno
  invisible()
}
####
## Fim
# 
