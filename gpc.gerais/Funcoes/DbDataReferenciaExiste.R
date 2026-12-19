#' Verifica se existe algum registro na data de referencia
#'
#' @param tabela Tabela do banco de dados
#' @param dataReferencia Data de referencia
#'
#' @returns Logico indicando se existe ou nao registro na data de referencia
#' @export
#'
#' @examples
DbDataReferenciaExiste <- function(tabela, dataReferencia){
  
  # Verifica se a tabela existe
  existeTabela <- dbExistsTable(
    conn = ConexaoDB(),
    name = tabela
  )
  
  # Se a tabela nao existe
  if(!existeTabela){
    
    # Indica que nao ha registros
    existeRegistro <- FALSE
    
    # Retorno da funcao
    return(existeRegistro)
    
  }
  
  # Verifica se ha registro na data referencia
  dados <- dbGetQuery(
    conn = ConexaoDB(),
    statement = glue("
      SELECT 
        1 AS EXISTE_REGISTRO
      FROM
        {tabela}
      WHERE 
        DATA_REFERENCIA = TO_DATE('{dataReferencia}', 'YYYY-MM-DD') AND ROWNUM = 1
    ")
  ) |> 
    collect()
  
  # Verifica se existe registro
  existeRegistro <- nrow(dados) > 0L
  
  # Retorno da funcao
  return(existeRegistro)
}
####
## Fim
#
