#' @title Obter a Conexão com o Oracle Database
#'
#' @usage
#' ConexaoDB()
#'
#' @description
#' Retorna a conexão global `conexaoDB` com o Oracle Database ou cria uma nova conexão,
#' quando não existe conexão Oracle no ambiente global.
#'
#' @details
#' A conexão existente é reutilizada quando é da classe `OraConnection` e
#' `parSys$DB == "Oracle"`. Caso contrário, as conexões abertas são encerradas por
#' \code{\link{DbDisconnectAll}} e uma nova conexão é criada com
#' \code{\link[ROracle]{Oracle}}, usando `parSys$Dbname`, `parSys$Username` e
#' `parSys$Password`, com leitura e escrita em lotes de 250.000 linhas. Antes de
#' conectar, `ORA_SDTZ` é fixada em `UTC`, para que a sessão Oracle use o mesmo fuso do
#' R (`TZ = "UTC"`, fixado por \code{\link{Library}}).
#'
#' Fora do RStudio (execução em lote), a sessão é configurada pelo script SQL indicado
#' na variável de ambiente `R_ORACLE_OLAP_SESSION`.
#'
#' A função não testa se a conexão reutilizada continua válida; essa recuperação é
#' feita por \code{\link{Db}}, que descarta a conexão e tenta novamente em caso de erro.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(ConexaoDB, code = FALSE),
#'   "ConexaoDB_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(ConexaoDB, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "ConexaoDB_dependencias")`
#'
#' @returns Objeto `OraConnection`, também atribuído a `conexaoDB` no ambiente global.
#'
#' @seealso \code{\link{Db}}, \code{\link{DbDisconnectAll}}, \code{\link[DBI]{dbConnect}}
#'
#' @references
#' Mukhin, D.; James, D. A.; Luciani, J. ROracle: OCI Based Oracle Database Interface.
#' \url{https://cran.r-project.org/package=ROracle}
#'
#' @examples
#' \dontrun{
#' DBI::dbGetQuery(ConexaoDB(), "SELECT 1 FROM DUAL")
#' }
#'
#' @importFrom DBI dbConnect dbGetQuery
#' @importFrom glue glue
#' @importFrom ROracle Oracle
#' @importFrom rstudioapi isAvailable
#' @export
ConexaoDB <- function(){
  
  # Retorna a conexao existente quando ja e uma conexao Oracle valida no ambiente global
  if(exists("conexaoDB") && ((as.character(class(conexaoDB))) == 'OraConnection') && (parSys$DB == "Oracle")){
    # Retorna conexao
    return(conexaoDB)
  }
  
  # Se possui conexao aberta em outro banco de dados ou nao reconhecida
  if(exists("conexaoDB")){
    # Desconecta do banco
    try(DbDisconnectAll(), silent = TRUE)
  }
  
  # Fixa o fuso da sessao Oracle em UTC, lido pelo OCI na abertura da sessao
  Sys.setenv(ORA_SDTZ = "UTC")

  # Cria conexao com banco de dados
  conexaoDB <<- tryCatch(
    expr = DBI::dbConnect(
      drv = ROracle::Oracle(
        unicode_as_utf8 = FALSE,
        sparse = FALSE,
        ora.attributes = FALSE,
        ora.objects = FALSE,
        interruptible = FALSE
      ),
      dbname = parSys$Dbname,
      username = parSys$Username,
      password = parSys$Password,
      prefetch = TRUE,
      bulk_read = 250000L,
      bulk_write = 250000L,
      stmt_cache = 1000L,
      external_credentials = FALSE, 
      sysdba = FALSE
    ),
    error = function(erro){
      stop(glue::glue("
        ERRO FATAL ao criar a conexão com Oracle database
        ---------------
        {erro$message}"
      ), call. = TRUE)
    }
  )
  
  # Busca script de configuracao da sessao olap
  configSessionOLAP <- paste0(readLines(Sys.getenv("R_ORACLE_OLAP_SESSION")), collapse = "\n")
  
  # Se NAO esta no console do RStudio
  if(!rstudioapi::isAvailable()){  
      
    # Configuracoes de otimizacao da sessao
    tryCatch(
      expr = DBI::dbGetQuery(
        conn = conexaoDB, 
        statement = configSessionOLAP
      ),
      error = function(erro) {
        stop(glue::glue("
          ERRO FATAL ao configurar a conexão com Oracle database
          ---------------
          {erro$message}"
        ), call. = TRUE)
      }
    )
  }    
  
  # Retorna conexao com banco de dados
  return(conexaoDB)
}
####
## Fim
#

