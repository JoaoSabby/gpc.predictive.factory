#' @title Finalizar a Execução de um Node
#'
#' @usage
#' TerminateNodeRun()
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Executa as finalizações de segurança de um node ou de uma execução do pipeline,
#' encerrando todas as conexões de banco de dados abertas.
#'
#' @details
#' É registrada com `on.exit(TerminateNodeRun())` em `RunPipeline()` e nas 22 funções
#' `GenerateFeatureLineage_IM_ML_*`. Dessa forma, as conexões são fechadas também quando a
#' função chamadora termina com erro.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(TerminateNodeRun, prefix = "##", code = FALSE,
#'   narrow = TRUE), "TerminateNodeRun_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(TerminateNodeRun, max_depth = 2,
#'   show_imports = "packages", lines = FALSE), "TerminateNodeRun_dependencias")`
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
#' @seealso \code{\link{InitializeNodeRun}}, \code{\link{RunPipeline}},
#'   \code{\link[base]{on.exit}}
#'
#' @references
#' DBI: R Database Interface.
#' \url{https://dbi.r-dbi.org/}
#'
#' @examples
#' \dontrun{
#' funcaoComBanco <- function(){
#'   on.exit(TerminateNodeRun())
#'   # consultas ao banco de dados
#' }
#' }
#'
#' @export
TerminateNodeRun <- function(){
  
  ## Encerramento das conexoes de banco de dados
  # Desconecao do banco de dados
  DbDisconnectAll()
  
  ## Retorno invisivel
  # Funcao sem retorno
  invisible()
}
####
## Fim
# 
