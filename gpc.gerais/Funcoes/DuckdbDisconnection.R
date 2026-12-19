#' @title Fecha a conexão DuckDB registrada pelo projeto
#'
#' @usage DuckdbDisconnection()
#'
#' @description Fecha a conexão gerenciada por \code{DuckdbConnection()} e
#'   remove seu registro da opção e do ambiente global.
#'
#' @details
#'   Uma conexão válida é encerrada por \code{dbDisconnect()}. Uma conexão
#'   já inválida tem seu registro removido. A rotina pode ser chamada
#'   repetidamente durante a limpeza do processamento.
#'
#'   O DuckDB encerra a instância associada quando sua última conexão é
#'   fechada. A instância permanece disponível para outras conexões
#'   abertas ao mesmo banco.
#'
#' @section Limpeza em caso de erro:
#'   Em um script de nível superior, registre a chamada no argumento
#'   \code{finally} de \code{tryCatch()}. Dentro de uma função, registre-a
#'   com \code{on.exit()}. A limpeza é executada quando \code{stop()}
#'   encerra o bloco ou a função sob sua responsabilidade.
#'
#' @return Invisivelmente, \code{TRUE} se uma conexão válida foi fechada,
#'   ou \code{FALSE} quando a conexão estava ausente ou já encerrada.
#'   Uma falha durante o fechamento é sinalizada ao código chamador.
#'
#' @seealso \code{DuckdbConnection()}, \code{\link[DBI]{dbDisconnect}},
#'   \code{\link[base]{tryCatch}}, \code{\link[base]{on.exit}}
#'
#' @references
#' \itemize{
#'   \item DBI. Encerramento de conexões de banco de dados.
#'     \url{https://dbi.r-dbi.org/reference/dbDisconnect.html}
#'   \item DuckDB. Ciclo de vida da instância e das conexões em R.
#'     \url{https://r.duckdb.org/reference/duckdb.html}
#'   \item R Core Team. Tratamento de condições e execução de \code{finally}.
#'     \url{https://stat.ethz.ch/R-manual/R-devel/library/base/html/conditions.html}
#' }
#'
#' @examples
#' \dontrun{
#' tryCatch(
#'   {
#'     duckdbConnection <- DuckdbConnection()
#'     dbGetQuery(duckdbConnection, "SELECT DUMMY FROM ora.DUAL")
#'   },
#'   finally = try(DuckdbDisconnection())
#' )
#' }
#' @export
DuckdbDisconnection <- function(){
  
  # Recupera a conexao registrada sem abrir outra instancia durante a limpeza
  duckdbConnection <- get0("duckdbConnection", envir = .GlobalEnv, inherits = FALSE)
  
  # Se nao encontrou a conexao
  if(!inherits(duckdbConnection, "duckdb_connection")){
    return(invisible(FALSE))
  }

  # Fecha o handle ativo. Um erro mantem o registro disponivel para nova tentativa
  if(dbIsValid(duckdbConnection)){
    dbDisconnect(duckdbConnection)
  }
  
  # Limpa tambem o default da opcao, que pode referenciar o handle da versao antiga
  define_option(
    option = "duckdbConnection",
    desc = "Desconexao com o DuckDB",
    default = NULL,
    envir = .GlobalEnv
  )
  
  opt_set("duckdbConnection", NULL, env = .GlobalEnv)
  rm(list = "duckdbConnection", envir = .GlobalEnv)
  
  # Indica que desconectou com sucesso
  return(invisible(TRUE))
}
