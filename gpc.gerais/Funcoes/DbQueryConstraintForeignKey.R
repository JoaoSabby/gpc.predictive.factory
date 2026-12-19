#' Busca chaves estrangeiras 
#'
#' @param filterRemoveTables 
#'
#' @returns
#' @export
#'
#' @examples
DbTableConstraintForeignKey <- function(filterRemoveTables){
  
  # Busca script de consulta
  scriptConstraintForeKey <- readLines(
    con = "/soft/bdq/link/ufrgs/gpc.hpc/oracle_scripts/query_constraint_foreign_key.sql"
  ) |> 
    paste(collapse =  "\n")
  
  # Executa query
  result <- dbGetQuery(
    conn = ConexaoDB(),
    statement = scriptConstraintForeKey
  ) |> 
    as_tibble() |>
    collect() |> 
    transmute(
      TABLE_NAME = factor(TABLE_NAME),
      COLUMN_NAMES = factor(COLUMN_NAMES),
      REFERENCED_TABLE = factor(REFERENCED_TABLE),
      REFERENCED_COLUMN = factor(REFERENCED_COLUMN),
      CASCADE_RULE = factor(CASCADE_RULE),
      ENABLE_FLAG = as.logical(ENABLE_FLAG),
      VALIDATE_FLAG = as.logical(VALIDATE_FLAG)
    )
  print(result, n = 100)
  
  # Retorna tabela com todas as constrains
  return(result)
}
####
## Fim
# 