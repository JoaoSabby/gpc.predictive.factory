#' @title Criar Controlador Local do crew
#'
#' @usage
#' CreateCrewController(name, workers = 1L, backup = NULL)
#'
#' @description
#' Cria um controlador local do \pkg{crew} com a configuração padrão do projeto para
#' execução paralela de targets.
#'
#' @details
#' A configuração fixa: tempo máximo de 3.600 s para iniciar o worker
#' (`seconds_timeout`), encerramento após 1.200 s ocioso (`seconds_idle`), até 10
#' falhas por tarefa (`crashes_max`) e preservação de variáveis globais, opções e
#' pacotes entre tarefas (`reset_* = FALSE`), sem coleta de lixo entre tarefas.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(CreateCrewController, code = FALSE),
#'   "CreateCrewController_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(CreateCrewController, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "CreateCrewController_dependencias")`
#'
#' @param name Caractere com o nome do controlador, usado em `tar_resources()`.
#' @param workers Inteiro com o número máximo de workers. Padrão `1L`.
#' @param backup Controlador de reserva para tarefas que excedem `crashes_max`, ou
#'   `NULL`.
#'
#' @returns Objeto controlador do \pkg{crew} (`crew_class_controller`).
#'
#' @seealso \code{\link[crew]{crew_controller_local}},
#'   \code{\link[crew]{crew_controller_group}}
#'
#' @references
#' Landau, W. M. crew: A Distributed Worker Launcher Framework.
#' \url{https://wlandau.github.io/crew/}
#'
#' @examples
#' \dontrun{
#' controlador <- CreateCrewController("tuning", workers = 4L)
#' }
#'
#' @importFrom crew crew_controller_local
#' @export
CreateCrewController <- function(
    name, 
    workers = 1L, 
    backup = NULL
){
  
  # Cria crew controller 
  crewController <- crew_controller_local(
    name = name,
    workers = workers,
    seconds_timeout = 3600L, 
    seconds_idle = 1200L,
    tasks_timers = 0L,
    garbage_collection = FALSE,
    reset_globals = FALSE,
    reset_options = FALSE,
    reset_packages = FALSE,
    crashes_max = 10L,
    backup = backup
  )
  
  # Retorna configuracao do controller 
  return(crewController)
}
####
## Fim
# 
