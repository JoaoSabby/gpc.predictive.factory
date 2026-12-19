#' Busca informacoes sobre uma tabela no banco de dados
#'
#' @param nomeTabela Nome da tabela
#'
#' @returns Informacoes sobre as colunas, indices e particionamentos
#' @export
#'
#' @examples
DbTableInfo <- function(nomeTabela){
  
  # Padrao em maiusculo
  nomeTabela <- str_to_upper(nomeTabela)
  
  # Verifica se a tabela existe
  existsTable <- dbExistsTable(
    conn = ConexaoDB(),
    name = nomeTabela
  )
  
  # Se a tabela ainda existe
  if(!existsTable){
    
    Msg(silver(glue("Tabela {nomeTabela} nao existe!")))
    
    # Retorno invisibel
    return(invisible(TRUE))
  } 
  
  # Busca informacoes sobre as colunas, indices e particionamentos
  tableInfo <- list(
    Table = nomeTabela,
    Columns = try(
      expr = dbGetQuery(
        conn = ConexaoDB(), 
        statement = glue("
          SELECT 
            column_name,
            CASE 
              WHEN data_type = 'NUMBER' THEN
                CASE 
                  WHEN data_precision IS NULL AND (data_scale = 0 OR data_scale IS NULL) THEN 
                    'INTEGER(' || data_precision || ')'
                  WHEN data_precision IS NOT NULL AND (data_scale = 0 OR data_scale IS NULL) THEN 
                    'NUMBER(' || data_precision || ')'
                ELSE 
                  'NUMBER(' || data_precision || ',' || data_scale || ')'
                END
              WHEN data_type IN ('VARCHAR2', 'CHAR') THEN 
                data_type || '(' || data_length || ')'
              ELSE 
                data_type 
              END AS data_type,
            nullable
          FROM 
            all_tab_columns 
          WHERE 
            table_name = '{nomeTabela}' 
          ORDER BY 
            column_id
        ")
      ) |> 
        as_tibble(),
      silent = TRUE
    ),
    Indexes = try(
      expr = dbGetQuery(
        conn = ConexaoDB(), 
        statement = glue("
          SELECT 
            a.index_name, 
            a.index_type, 
            a.uniqueness, 
            LISTAGG(b.column_name, ', ') WITHIN GROUP (ORDER BY b.column_position) AS campos_do_indice 
          FROM 
            all_indexes a 
          JOIN 
            all_ind_columns b 
              ON 
                a.index_name = b.index_name AND a.owner = b.index_owner 
              WHERE 
                a.table_name = '{nomeTabela}' 
          GROUP BY 
            a.index_name, a.index_type, a.uniqueness
        ")
      ) |> 
        as_tibble(),
      silent = TRUE
    ),
    Partitions = try(
      expr = dbGetQuery(
        conn = ConexaoDB(), 
        statement = glue("
          SELECT 
            partitioning_type, partition_count, status 
          FROM 
            all_part_tables 
          WHERE 
            table_name = '{nomeTabela}'
        ")
      ) |> 
        as_tibble(),
      silent = TRUE
    )
  )

  # Retorno da funcao
  return(tableInfo)
}
####
## Fim
#
