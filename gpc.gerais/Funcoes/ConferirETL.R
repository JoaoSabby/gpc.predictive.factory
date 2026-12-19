#' Confere a importacao com csv
#'
#' @param tableName 
#'
#' @returns
#' @export
#'
#' @examples
ConferirETL <- function(tableName = NA_character_){
  
  # Busca no dicionario
  tabela <- metadadosDatabase$NomesTabelas |> 
    filter(
      Nome == tableName
    ) |> 
    pull(Tabela)
  
  # Se nao encontrou
  if(length(tabela) == 0){
    stop("Tabela inexistente")
  }

  # Tabela com txt's de origem
  txtOrigem <- tibble(
    txt = list.files(
      path = "/soft/bdq/backup/csv",
      pattern = glue::glue("^{tabela}_[0-9]{{8}}\\.txt$"),
      full.names = TRUE,
      all.files = TRUE,
      recursive = TRUE,
      include.dirs = TRUE,
      ignore.case = TRUE
    )  
  )|> 
    mutate(
      n_rows_origem = ContarLinhasCsv(txt),
      data = DataNoPrimeiroDia(ymd(str_extract(basename(txt), "[0-9]{8}")))
    ) |> 
    select(data, n_rows_origem, txt) |> 
    arrange(txt) |> 
    distinct(data, .keep_all = TRUE) |> 
    arrange(data)

  
  # Tabela com csv's otimizados
  csvOtimizado <- tibble(
    csv = list.files(
      path = "/soft/bdq/data/ufrgs/gpc.etl.oracle/Dados",
      pattern = glue::glue("^{tabela}_{tableName}_[0-9]{{8}}\\.csv$"),
      full.names = TRUE,
      all.files = TRUE,
      recursive = TRUE,
      include.dirs = TRUE,
      ignore.case = TRUE
    )
  ) |> 
    mutate(
      n_rows_otimizado = ContarLinhasCsv(csv),
      data = DataNoPrimeiroDia(ymd(str_extract(csv, "[0-9]{8}.*$")))
    ) |> 
    select(data, n_rows_otimizado, csv) |> 
    arrange(csv) |> 
    distinct(data, .keep_all = TRUE) |> 
    arrange(data)
  
  # Busca quantidade de linhas
  dbTable <- Db("LOAD_REGISTRY") |> 
    filter(
      !is.na(DATA_REFERENCIA),
      NOME_TABELA == tableName
    ) |> 
    select(
      data = DATA_REFERENCIA,
      n_rows_oracle = QUANTIDADE_REGISTROS
    ) |>
    arrange(data) |> 
    collect() |> 
    left_join(
      DbQueryPartitionDATA_REFERENCIA(tableName) |>
        filter(
          !is.na(DATA_REFERENCIA)
        ) |> 
        transmute(
          data = DATA_REFERENCIA, 
          partition = PARTITION_NAME
        ) |> 
        arrange(data) |> 
        collect(),
      by = "data"
    ) |> 
    arrange(data)
  
  # Junta
  dados <- txtOrigem |> 
    full_join(
      csvOtimizado,
      by = "data"
    ) |>
    full_join(
      dbTable ,
      by = "data"
    ) |> 
    transmute(
      table_name = tableName,
      data,
      partition,
      n_rows_origem = as.integer64(n_rows_origem), # Remove cabecalho
      n_rows_otimizado = as.integer64(n_rows_otimizado - 1L),  # Remove cabecalho 
      diff_otimizado_origem = as.integer64(n_rows_otimizado - n_rows_origem),
      n_rows_oracle = as.integer64(coalesce(n_rows_oracle, 0L)),
      diff_oracle_otimizado = as.integer64(n_rows_oracle - n_rows_otimizado),
      txt_origem = txt,
      csv_otimizado = csv 
    ) |> 
    nest(
      files = c(txt_origem, csv_otimizado)
    ) |> 
    arrange(data)
  
  # Retorna tabela com quantidade de linhas
  return(dados) 
}
####
## Fim
# 
