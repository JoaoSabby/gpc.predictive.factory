#' Query partition
#'
#' @param tableName 
#'
#' @returns
#' @export
#'
#' @examples
DbQueryPartition <- function(tableName){
  
  # Query partition
  partitions <- dbGetQuery(
    conn = ConexaoDB(),
    statement = glue::glue("
      SELECT 
        PARTITION_NAME,
        PARTITION_POSITION
      FROM 
        XMLTABLE(
          '/ROWSET/ROW'
          PASSING DBMS_XMLGEN.GETXMLTYPE(
            'SELECT PARTITION_NAME, PARTITION_POSITION
             FROM USER_TAB_PARTITIONS 
             WHERE TABLE_NAME = ''{tableName}'''
          )
          COLUMNS 
            PARTITION_NAME VARCHAR2(128),
            PARTITION_POSITION NUMBER
        )
      ORDER BY 
        PARTITION_POSITION DESC
    ")
  ) |> 
    as_tibble()
  
  # Retorna particoes da tabela
  return(partitions)
}
####
## Fim
# 