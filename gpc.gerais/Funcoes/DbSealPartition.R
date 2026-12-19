#' Title
#'
#' @param tableName 
#'
#' @returns
#' @export
#'
#' @examples
DbSealPartition <- function(tableName){
  
  dbExecute(
    conn = ConexaoDB(),
    statement = TemplateRender(
      fileTemplate = "ddl_seal_partitions_data_referencia.sql",
      tagsTemplate = list(
        tag_table_name = tableName
      )
    ) |> 
      glue::glue_sql(templateContent, .con = ConexaoDB())  
  )
  
  # Busca as particoes
  partitions <- DbQueryPartition(tableName)
  
  # Retorna particoes
  return(partitions)
}
####
## Fim
# 
