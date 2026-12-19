#' Recarga de todos os dados de uma tabela a partir dos csv otimizados
#'
#' @param tableName 
#'
#' @returns
#' @export
#'
#' @examples
InjestionFullTableCsvOtimizadoToOracle <- function(tableName = "TRANSACOES", startDate = ymd("2023-01-01")){
  
  # Padroniza nome de tabela
  tableName <- toupper(tableName)
  
  # Verifica se tabela esta vazia
  is_table_empty <- Db(tableName, exibirTabela = FALSE) |> 
    summarise(
      QTD_LINHAS = n()
    ) |> 
    filter(
      (QTD_LINHAS == 0L)
    ) |> 
    DbExists()
    
  # Se tabela possui registros
  if(!is_table_empty){
    return(invisible(FALSE))
  }
  
  # Buscas arquivos csv otimizados
  csvOtimizados = tibble(
    csv_file = list.files(
      path = "/soft/bdq/data/ufrgs/gpc.etl.oracle/Dados",
      pattern = glue::glue(".*_{tableName}_[0-9]{{8}}\\.csv$"),
      full.names = TRUE,
      all.files = TRUE,
      recursive = TRUE,
      include.dirs = TRUE,
      ignore.case = TRUE
    )
  ) |> 
    filter(
      !str_detect(tolower(csv_file), "old|deletar")
    ) |> 
    mutate(
      data = DataNoPrimeiroDia(ymd(str_extract(csv_file, "[0-9]{8}.*$")))
    ) |> 
    filter(
      data >= startDate
    ) |> 
    select(data, csv_file) |> 
    arrange(csv_file)
  
  # Monta control file loader para sqlldr
  controlFileLoader <- TemplateRenderControlFileLoader(
    tableName = tableName,
    csvFiles = csvOtimizados$csv_file
  )
  
  # Oracle Control File Loader
  controlFile <- glue::glue("/soft/bdq/data/ufrgs/gpc.etl.oracle/Dados/full_reload/InjestionFullTableCsvOtimizadoToOracle_{tableName}.ctl")
  
  # Oracle Control File Loader log execucao
  logFile <- sub('\\.ctl$', '.log', controlFile)
  
  # Gravacao
  write(
    x = controlFileLoader,
    file = controlFile
  )
  
  # Monta argumentos
  argumentos <- glue::glue(
    "{parSys$Username}/{parSys$Password}@{parSys$Dbname} control={controlFile} log={logFile}"
  )
  
  # Executa processamento
  result <- system2(
    command = "sqlldr",
    stderr = TRUE,
    stdout = TRUE,
    args = argumentos,
    wait = TRUE
  )

  # rm -rf /soft/bdq/data/ufrgs/gpc.etl.oracle/Dados/full_reload/InjestionFullTableCsvOtimizadoToOracle_TRANSACOES.log
    
  # sqlldr BDQ/pocUFRGS@BDQDBD control=/soft/bdq/data/ufrgs/gpc.etl.oracle/Dados/full_reload/InjestionFullTableCsvOtimizadoToOracle_TRANSACOES.ctl log=/soft/bdq/data/ufrgs/gpc.etl.oracle/Dados/full_reload/InjestionFullTableCsvOtimizadoToOracle_TRANSACOES.log
  cat(controlFileLoader)
  
  # Retorno de sucesso
  return(invisible(TRUE))
}
####
## Fim
#
