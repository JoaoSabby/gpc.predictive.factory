#' @title Conexão Persistente do DuckDB com os Catálogos do Projeto
#'
#' @usage
#' DuckdbConnection(storagePath = Sys.getenv("DUCKDB_STORAGE_PATH"))
#'
#' @description
#' Abre, uma única vez por sessão, a conexão do DuckDB usada pelo projeto e anexa os
#' catálogos de trabalho: `im`, `ora`, `ora_bulk` e `dk`. Nas chamadas seguintes,
#' devolve a conexão já aberta.
#'
#' @details
#' A conexão principal é aberta em memória (`:memory:`), local ao processo, com os
#' diretórios de extensões, de secrets e de spill configurados, e carrega as extensões
#' usadas pelo departamento. Em seguida, anexa os catálogos, cujos nomes são os prefixos
#' oficiais das tabelas nas consultas:
#'
#' | Prefixo | Conexão |
#' |:---|:---|
#' | `im` | Banco em memória, como cliente do servidor Quack em `QUACK_SERVER_ADDRESS_IM` (porta 9496) |
#' | `ora` | Oracle Database pela extensão `oracle` (secret `ORACLE_CONNECTION`) |
#' | `ora_bulk` | Oracle Database pela extensão `oraduck`, para cargas em lote (secret `ORADUCK_CONNECTION`) |
#' | `dk` | Banco nativo do DuckDB, como cliente do servidor Quack em `QUACK_SERVER_ADDRESS_DK` (porta 9494) |
#'
#' Os catálogos `dk` e `im` são servidos por dois servidores Quack já em execução, um para
#' o banco nativo e outro para o banco em memória, de modo que todos os processos do
#' pipeline (o principal e os workers `crew`) compartilham as mesmas tabelas. Os endereços
#' completos, com a porta, vêm das variáveis de ambiente `QUACK_SERVER_ADDRESS_DK` e
#' `QUACK_SERVER_ADDRESS_IM`, e o token, de `QUACK_SERVER_TOKEN`; nenhum token fica
#' escrito no código. As credenciais do Oracle vêm de `parSys`, definido pelo
#' `.Rprofile` corporativo.
#'
#' A conexão é guardada na opção `duckdbConnection` e na variável global de mesmo nome.
#'
#' O cliente Quack carrega as definições das tabelas de `dk` e `im` no momento do
#' `ATTACH`. Como os workers `crew` são processos de longa duração, uma tabela criada por
#' outro processo depois do `ATTACH` ficaria invisível. Por isso, a cada reutilização da
#' conexão, a função chama `quack_clear_cache()`, que descarta o catálogo em cache e faz a
#' próxima consulta recarregá-lo do servidor. Numa transação abortada a limpeza falha;
#' a falha é ignorada para que o chamador consiga executar o `ROLLBACK`.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(DuckdbConnection, code = FALSE),
#'   "DuckdbConnection_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(DuckdbConnection, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "DuckdbConnection_dependencias")`
#'
#' @param storagePath Caminho da pasta de trabalho do DuckDB, onde ficam os secrets
#'   (padrão: variável de ambiente `DUCKDB_STORAGE_PATH`).
#'
#' @returns Objeto `DBIConnection` do DuckDB, invisível.
#'
#' @seealso \code{\link[duckdb]{duckdb}}, \code{\link[DBI]{dbConnect}}
#'
#' @references
#' DuckDB Foundation. ATTACH and DETACH Statements.
#' \url{https://duckdb.org/docs/sql/statements/attach}
#'
#' DuckDB Foundation. Quack Remote Protocol.
#' \url{https://duckdb.org/docs/current/quack/overview}
#'
#' @examples
#' \dontrun{
#' con <- DuckdbConnection()
#' DBI::dbGetQuery(con, "SELECT database_name FROM duckdb_databases()")
#' }
#'
#' @importFrom DBI dbConnect dbExecute dbGetQuery dbIsValid dbQuoteString
#' @importFrom duckdb duckdb
#' @importFrom fs dir_create
#' @importFrom glue glue glue_sql
#' @importFrom options define_option
#'
#' @export
DuckdbConnection <- function(storagePath = Sys.getenv("DUCKDB_STORAGE_PATH")){
  
  # Busca conexao ja existente
  duckdbConnection <- GetConfig("duckdbConnection")
  
  # Se possui conexao ativa, descarta o catalogo Quack em cache e devolve a conexao.
  # O cliente Quack carrega as definicoes das tabelas no ATTACH; sem a limpeza, um
  # processo nao enxerga tabelas criadas depois por outro processo do pipeline. Numa
  # transacao abortada a limpeza falha; a conexao segue para que o chamador execute o
  # ROLLBACK, e o catalogo e recarregado na chamada seguinte
  if(!is.null(duckdbConnection) && DBI::dbIsValid(duckdbConnection)){
    tryCatch(
      expr = DBI::dbGetQuery(conn = duckdbConnection, statement = "SELECT * FROM quack_clear_cache()"),
      error = \(erro) NULL
    )
    return(duckdbConnection)
  }
  
  # Permissoes das pastas
  Sys.umask("0002")
  
  # Pasta de trabalho, com os secrets
  fs::dir_create(path = storagePath, recurse = TRUE)
  
  # Pasta temporaria
  tempDirectory <- file.path(tempdir(), "duckdb")
  fs::dir_create(path = tempDirectory, recurse = TRUE)
  
  # Secretes directory
  secretDirectory <- file.path(storagePath, "secrets")
  fs::dir_create(path = secretDirectory, recurse = TRUE)
  
  # Cria a conexao principal em memoria
  duckdbConnection <- DBI::dbConnect(
    drv = duckdb::duckdb(
      dbdir = ":memory:",
      read_only = FALSE,
      bigint = "integer64",
      config = list(
        home_directory = "/opt/hpc/devtools/duckdb",
        extension_directory = "/opt/hpc/devtools/duckdb/extensions",
        secret_directory = secretDirectory,
        temp_directory = tempDirectory,
        threads = Sys.getenv("THREADS_LIMIT"),
        memory_limit = Sys.getenv("HPC_MAX_RAM"),
        allow_unsigned_extensions = "true",
        autoinstall_known_extensions = "true",
        allow_community_extensions = "true",
        allow_extensions_metadata_mismatch = "true",
        force_compression = "auto",
        autoload_known_extensions = "true",
        enable_optimizer = "true"
      )
    ),
    timezone_out = "America/Sao_Paulo",
    map = "data.frame",
    arrow = TRUE
  )
  
  # Guarda a conexao com o banco de dados
  options::define_option(
    option = "duckdbConnection",
    desc = "Conexão com o duckdb",
    default = duckdbConnection,
    envir = .GlobalEnv
  )
  
  # Atribui como variavel global
  assign("duckdbConnection", value = duckdbConnection, envir = .GlobalEnv)
  
  # Configuracoes do duckdb
  DBI::dbExecute(duckdbConnection, glue::glue_sql("SET PRESERVE_INSERTION_ORDER = FALSE;", .con = duckdbConnection))
  DBI::dbExecute(duckdbConnection, glue::glue_sql("SET ENABLE_OBJECT_CACHE = TRUE;", .con = duckdbConnection))
  DBI::dbExecute(duckdbConnection, glue::glue_sql("SET PRESERVE_INSERTION_ORDER = FALSE;", .con = duckdbConnection))
  DBI::dbExecute(duckdbConnection, glue::glue_sql("SET ENABLE_OBJECT_CACHE = TRUE;", .con = duckdbConnection))
  DBI::dbExecute(duckdbConnection, glue::glue_sql("SET EXTENSION_DIRECTORY = '/opt/hpc/devtools/duckdb/extensions';", .con = duckdbConnection))
  DBI::dbExecute(duckdbConnection, glue::glue_sql("SET CUSTOM_EXTENSION_REPOSITORY = 'https://raw.githubusercontent.com/JoaoSabby/duckdb_extensions/main';", .con = duckdbConnection))
  
  tempDirSpill <- glue::glue("{tempdir()}/duckdb_spill")
  DBI::dbExecute(duckdbConnection, glue::glue_sql("SET TEMP_DIRECTORY = {tempDirSpill};", .con = duckdbConnection))
  DBI::dbExecute(duckdbConnection, glue::glue_sql("SET THREADS = {Sys.getenv('THREADS_LIMIT')};", .con = duckdbConnection))
  DBI::dbExecute(duckdbConnection, glue::glue_sql("SET MEMORY_LIMIT = {Sys.getenv('HPC_MAX_RAM')};", .con = duckdbConnection))

  # Carrega extencoes
  Sys.setenv(QUERY_FARM_TELEMETRY_OPT_OUT = "1")
  
  # Extensoes duckdb
  map(
    .x = c(
      "quack",
      "oracle",
      "oraduck",
      "finetype",
      "parquet",
      "excel",
      "encodings",
      "httpfs",
      "units",
      "toml",
      "stats_duck",
      "nanoarrow",
      "mlpack",
      "markdown",
      "json_schema",
      "json",
      "finetype",
      "decimal_arithmetic",
      "compression_fs",
      "fts",
      "yaml",
      "infera",
      "nanoarrow",
      "pdf",
      "compression_fs"
    ),
    .f = function(extension, duckdbConnection){
      DBI::dbExecute(duckdbConnection, glue::glue("LOAD {extension}"))
    },
    duckdbConnection = duckdbConnection
  ) |> invisible()
  
  # Conexao com Oracle com extension oraduck
  DBI::dbExecute(
    conn = duckdbConnection,
    statement = glue::glue("
      CREATE OR REPLACE TEMPORARY SECRET ORADUCK_CONNECTION (
        TYPE oraduck, 
        USER {DBI::dbQuoteString(duckdbConnection, parSys$Username)}, 
        PASSWORD {DBI::dbQuoteString(duckdbConnection, parSys$Password)}, 
        DSN {DBI::dbQuoteString(duckdbConnection, parSys$Dbname)}
      )
    ")
  )
  
  # Anexa o Oracle pela extensao oraduck como ora_bulk
  DBI::dbExecute(duckdbConnection, "ATTACH '' AS ora_bulk (TYPE oraduck, SECRET ORADUCK_CONNECTION)")
  
  # Conexao com Oracle com extension oracle
  DBI::dbExecute(
    conn = duckdbConnection,
    statement = glue::glue("
      CREATE OR REPLACE TEMPORARY SECRET ORACLE_CONNECTION (
        TYPE oracle, 
        USER {DBI::dbQuoteString(duckdbConnection, parSys$Username)}, 
        PASSWORD {DBI::dbQuoteString(duckdbConnection, parSys$Password)}, 
        SERVICE {DBI::dbQuoteString(duckdbConnection, parSys$Dbname)},
        WALLET_PATH '{Sys.getenv('TNS_ADMIN')}'
      )
    ")
  )
  
  # Anexa o Oracle pela extensao oracle como ora
  DBI::dbExecute(duckdbConnection, "ATTACH '' AS ora (TYPE oracle, SECRET ORACLE_CONNECTION)")
  
  DBI::dbGetQuery(
    conn = duckdbConnection,
    statement = glue::glue("PRAGMA version")
  )
  
  
  # Token do cliente Quack, lido do ambiente de execucao
  tokenQuack <- DBI::dbQuoteString(duckdbConnection, Sys.getenv("QUACK_SERVER_TOKEN"))

  # Anexa o banco nativo do DuckDB, servido pelo Quack, como dk
  DBI::dbExecute(
    conn = duckdbConnection,
    statement = glue::glue("ATTACH '{Sys.getenv('QUACK_SERVER_ADDRESS_DK')}' AS dk (TYPE quack, TOKEN {tokenQuack})")
  )

  # Anexa o banco em memoria, servido pelo Quack, como im
  DBI::dbExecute(
    conn = duckdbConnection,
    statement = glue::glue("ATTACH '{Sys.getenv('QUACK_SERVER_ADDRESS_IM')}' AS im (TYPE quack, TOKEN {tokenQuack})")
  )

  # Retorna o ponteiro de conexao ativo para controle de sessao
  return(invisible(duckdbConnection))
}
####
## Fim
# 
