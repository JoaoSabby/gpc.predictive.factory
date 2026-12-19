#' @title Construir o Pipeline de Inicialização
#'
#' @usage
#' BuildPipelineBegin()
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Cria o node `pipelineBegin`, que registra o início da execução e captura metadados do
#' usuário, do processo, do servidor e da sessão R.
#'
#' @details
#' Os dois nodes usam `tar_cue(mode = "always")` e, por isso, executam em toda chamada de
#' `tar_make()`. `tablesInitialized` cria as tabelas da execução em `im`
#' (`CreateMemoryTables()`) e é dependência de `CheckFeatureGenerationExists()`; assim, a
#' cada execução as tabelas de `im` ausentes são criadas e a verificação da geração de
#' features é refeita.
#'
#' @section Nodes do Pipeline:
#' +-----------------+------------------------------------------------------------------+
#' | Node            | Descrição, comando e dependências                                |
#' +=================+==================================================================+
#' | `pipelineBegin` | Inicialização do processo de modelagem. Comando: `list(Username, |
#' |                 | PID, ...)`. Depende de: nenhum.                                  |
#' +-----------------+------------------------------------------------------------------+
#' | `tablesInitial- | Cria as tabelas `ML_*` da execução em `im`. Comando:             |
#' | ized`           | `CreateMemoryTables()`. Depende de: `pipelineBegin`.             |
#' +-----------------+------------------------------------------------------------------+
#'
#' A lista do comando contém: `Username`, `PPID`, `PID`, `Inicio`, `UsedRAM`,
#' `Threads_limit` (opção `predy_threads_limit`), `Environment`, `Server` (tabela de
#' campos
#' e valores da saída de `lscpu`), `PlatformInfo`, `ExternalInfo` e `SessionInfo`.
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(BuildPipelineBegin, max_depth = 2,
#'   show_imports = "packages", lines = FALSE), "BuildPipelineBegin_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto e revista na versão 0.2.0 (node
#' `tablesInitialized`), em estágio homologado.
#'
#' @section Efeitos Colaterais:
#' - escreve no console a etapa de progresso do pipeline
#'   (`ShowPipelineBuildMessage()`);
#' - na execução do target: executa o comando de sistema `lscpu`.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(BuildPipelineBegin, prefix = "##", code = FALSE, narrow = TRUE),
#'   "BuildPipelineBegin_fluxo")`
#'
#' @returns Lista com dois objetos `tar_target` (`pipelineBegin` e `tablesInitialized`).
#'
#' @family Construção do Pipeline
#'
#' @seealso \code{\link{BuildPipeline}}, \code{\link{BuildPipelineFinish}},
#'   \code{\link[sessioninfo]{session_info}}, \code{\link[targets]{tar_cue}}
#'
#' @references
#' The targets R Package User Manual.
#' \url{https://books.ropensci.org/targets/}
#'
#' sessioninfo: R Session Information.
#' \url{https://sessioninfo.r-lib.org/}
#'
#' @examples
#' \dontrun{
#' listPipelineBegin <- BuildPipelineBegin()
#' }
#'
#' @importFrom lobstr mem_used
#' @importFrom ps ps_environ ps_pid ps_ppid ps_username
#' @importFrom sessioninfo external_info platform_info session_info
#' @importFrom targets tar_cue tar_target
#' @importFrom tibble tibble
#'
#' @export
BuildPipelineBegin <- function(){
  
  ## Construcao do node de inicializacao
  # Constroi pipeline 
  listPipelineBegin <- list(  
    tar_target(
      description = "inicializacao processo de modelagem preditiva",
      name = pipelineBegin,
      command = list(
        Username = ps::ps_username(),
        PPID = ps::ps_ppid(),
        PID = ps::ps_pid(), 
        Inicio = Sys.time(),
        UsedRAM = lobstr::mem_used(),
        Threads_limit = GetOption("predy_threads_limit"),
        Environment = ps::ps_environ(),
        # Cada linha do lscpu tem a forma "Campo: Valor"
        Server = local({
          linhasLscpu <- system("lscpu", intern = TRUE)
          tibble::tibble(
            Campo = trimws(sub(":.*$", "", linhasLscpu)),
            Valor = trimws(sub("^[^:]*:", "", linhasLscpu))
          )
        }),
        PlatformInfo = sessioninfo::platform_info(),
        ExternalInfo = sessioninfo::external_info(),
        SessionInfo  = sessioninfo::session_info()
      ),
      packages = character(),
      cue = tar_cue(
        mode = "always"
      )
    ),
    tar_target(
      description = "Criacao das tabelas ML_* da execucao no catalogo im",
      name = tablesInitialized,
      command = CreateMemoryTables(
        pipelineBegin = pipelineBegin
      ),
      cue = tar_cue(
        mode = "always"
      )
    )
  )
  
  ## Exibicao da etapa de progresso
  # Mensagem padronizada
  ShowPipelineBuildMessage("inicializacao do processo de modelagem preditiva")
  
  ## Retorno da lista de nodes
  # Retorna list do pipeline
  return(listPipelineBegin)
}
####
## Fim
#
