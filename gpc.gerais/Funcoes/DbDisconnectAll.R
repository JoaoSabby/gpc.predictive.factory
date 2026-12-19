#' @title Encerrar Todas as Conexões com o Oracle
#'
#' @usage
#' DbDisconnectAll()
#'
#' @description
#' Libera os resultados pendentes e encerra todas as conexões abertas pelo driver
#' \pkg{ROracle} na sessão do R, removendo a conexão global `conexaoDB`.
#'
#' @details
#' As conexões são obtidas com \code{\link[DBI]{dbListConnections}}; se o driver
#' falhar, a lista é considerada vazia. Erros ao liberar resultados ou desconectar
#' são ignorados, de modo que conexões já inválidas não interrompem a limpeza.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(DbDisconnectAll, code = FALSE),
#'   "DbDisconnectAll_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(DbDisconnectAll, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "DbDisconnectAll_dependencias")`
#'
#' @returns `TRUE`, invisível.
#'
#' @seealso \code{\link{ConexaoDB}}, \code{\link[DBI]{dbDisconnect}}
#'
#' @references
#' Mukhin, D.; James, D. A.; Luciani, J. ROracle: OCI Based Oracle Database Interface.
#' \url{https://cran.r-project.org/package=ROracle}
#'
#' @examples
#' \dontrun{
#' DbDisconnectAll()
#' }
#'
#' @importFrom DBI dbClearResult dbDisconnect dbListConnections dbListResults
#' @importFrom purrr walk
#' @importFrom ROracle Oracle
#' @export
DbDisconnectAll <- function(){
  
  # Busca conexoes em aberto
  conexoesAbertas <- tryCatch(
    expr = DBI::dbListConnections(ROracle::Oracle()),
    error = function(e) list() # Se o driver falhar, assume lista vazia
  )
  
  # Libera os resultados pendentes e encerra cada conexao
  purrr::walk(conexoesAbertas, function(conexaoZumbi){
    try(lapply(DBI::dbListResults(conexaoZumbi), DBI::dbClearResult), silent = TRUE)
    try(DBI::dbDisconnect(conexaoZumbi), silent = TRUE)
  })
  
  # Limpa endereco de conexao
  suppressWarnings(rm(conexaoDB, envir = .GlobalEnv))
  
  # Retorna sucesso invisivel
  return(invisible(TRUE))
}
####
## Fim
#
