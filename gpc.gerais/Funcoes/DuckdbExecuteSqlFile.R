#' Executa um template
#'
#' @param tagsTemplate 
#' @param template 
#'
#' @returns
#' @export
#'
#' @examples
DuckdbExecuteSqlFile <- function(sqlFile){
  
  sqlFile <- "/soft/bdq/link/ufrgs/gpc.hpc/duckdb_ddl_DQ_AUDIT_CONSTRAINT.sql"
  
  
  # Executa arquivo Exql
  if(!file.exists(sqlFile)){
    stop(glue::glue("Arquivo SQL nao encontrado: {sqlFile}"))
  }
  
  # Gera script sql
  sqlScript <- glue::glue_sql(paste0(readLines(con = sqlFile, warn = FALSE, encoding = "UTF-8"), collapse = "\n"), .con = DuckdbConnection())
  
  # Executa script
  tryCatch(
    expr = DBI::dbExecute(
      conn = DuckdbConnection(), 
      statement = sqlScript
    ),
    error = function(erro){
      stop(glue::glue("
      ERRO FATAL ao criar a conexão com Oracle database
      ---------------
      {erro$message}"
      ), call. = TRUE)
    }
  )
  
    dbGetQuery(DuckdbConnection(), "DESCRIBE DI_LOAD_MANIFEST")
  
  # Retorna resultado
  return(invisible(TRUE))
}
####
## Fim
# 