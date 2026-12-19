#' Busca campo no banco de dados
#'
#' @param campo 
#'
#' @returns
#' @export
#'
#' @examples
DbBuscarCampo <- function(columnName = "DQ_AUDIT_ID"){
  
  # Ajusta padrao
  columnName <- toupper(columnName)
  
  #  Busca estrutura da tabela
  estrutura <- dbGetQuery(
    conn = ConexaoDB(),
    statement = glue::glue("
      SELECT 
        TABLE_NAME, 
        COLUMN_NAME, 
        DATA_TYPE, 
        DATA_LENGTH,
        DATA_PRECISION,
        DATA_SCALE,
        NULLABLE
      FROM 
        USER_TAB_COLS
      WHERE 
        COLUMN_NAME LIKE '%{columnName}%'
      ORDER BY TABLE_NAME, COLUMN_NAME
    ")
  ) |> 
    as_tibble() 
    
  # Retorna estrutura
  return(estrutura)
}
####
## Fim
# 
