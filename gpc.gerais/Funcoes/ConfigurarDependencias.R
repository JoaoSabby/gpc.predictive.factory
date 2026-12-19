#' Tratar preferencias nos conflitos de funcoes entre pacotes
#'
#' Agrupa e define a prioridade de resolucao de conflitos de pacotes
#' para garantir a estabilidade do ecossistema de dados e modelagem
#'
#' @returns Configura a precedencia 
#' @export
ConfigurarDependencias <- function(){
  
  # Pacote de tratamento de conflitos
  library(conflicted, quietly = TRUE)
  
  # Algoritmos Especificos
  conflict_prefer_all("xgboost", quiet = TRUE)
  
  # Pacotes Nativos do R
  conflict_prefer_all("stats", quiet = TRUE)
  conflict_prefer_all("utils", quiet = TRUE)
  conflict_prefer_all("graphics", quiet = TRUE)
  conflict_prefer_all("grDevices", quiet = TRUE)  
  
  # Infraestrutura e Utilidades
  conflict_prefer_all("rlang", quiet = TRUE)
  conflict_prefer_all("compiler", quiet = TRUE)
  conflict_prefer_all("parallel", quiet = TRUE)
  conflict_prefer_all("glue", quiet = TRUE)
  conflict_prefer_all("crayon", quiet = TRUE)
  conflict_prefer_all("cli", quiet = TRUE)
  conflict_prefer("tic", "tictoc", quiet = TRUE)
  
  # Processamento Paralelo
  conflict_prefer_all("parallel", quiet = TRUE)
  conflict_prefer_all("future", quiet = TRUE)
  conflict_prefer_all("furrr", quiet = TRUE)
  conflict_prefer_all("crew", quiet = TRUE)
  
  # Strings e Datas
  conflict_prefer_all("stringi", quiet = TRUE)
  conflict_prefer_all("stringr", quiet = TRUE)
  conflict_prefer_all("forcats", quiet = TRUE)
  conflict_prefer_all("lubridate", quiet = TRUE)
  
  # Banco de Dados e Leitura de Arquivos
  # conflict_prefer_all("vroom", quiet = TRUE)
  conflict_prefer_all("qs2", quiet = TRUE)
  conflict_prefer_all("yaml", quiet = TRUE)
  # conflict_prefer_all("arrow", quiet = TRUE)
  
  # Big Data e Traducoes SQL
  # conflict_prefer_all("duckdb", quiet = TRUE)
  # conflict_prefer_all("duckplyr", quiet = TRUE)
  # conflict_prefer_all("data.table", quiet = TRUE)
  # conflict_prefer_all("dtplyr", quiet = TRUE)
  conflict_prefer_all("DBI", quiet = TRUE)
  conflict_prefer_all("dbplyr", quiet = TRUE)
  conflict_prefer_all("ROracle", quiet = TRUE)
  
  # Manipulacao de Dados Core Tidyverse
  conflict_prefer_all("purrr", quiet = TRUE)
  conflict_prefer_all("magrittr", quiet = TRUE)
  conflict_prefer_all("tibble", quiet = TRUE)
  conflict_prefer_all("tidyr", quiet = TRUE)
  conflict_prefer_all("dplyr", quiet = TRUE)
    
  # Machine Learning Tidymodels
  
  conflict_prefer_all("recipes", quiet = TRUE)
  conflict_prefer_all("themis", quiet = TRUE)
  conflict_prefer_all("workflows", quiet = TRUE)
  conflict_prefer_all("workflowsets", quiet = TRUE)
  conflict_prefer_all("rsample", quiet = TRUE)
  conflict_prefer_all("parsnip", quiet = TRUE)
  conflict_prefer_all("dials", quiet = TRUE)
  conflict_prefer_all("tune", quiet = TRUE)
  conflict_prefer_all("yardstick", quiet = TRUE)
  
  # Orquestracao e Grafos
  conflict_prefer_all("targets", quiet = TRUE)
  conflict_prefer_all("tarchetypes", quiet = TRUE)
  conflict_prefer_all("visNetwork", quiet = TRUE)
  
  # MLOps e Deploy
  conflict_prefer_all("butcher", quiet = TRUE)
  conflict_prefer_all("vetiver", quiet = TRUE)
  conflict_prefer_all("pins", quiet = TRUE)
  
  # Ajustes especificos
  suppressMessages(duckplyr::methods_restore())
  conflict_prefer("step", "stats", quiet = TRUE)
  
  # Mensagem de sucesso
  cli_alert_success("Preferências de funções e pacotes definidas para evitar conflitos")
  
  # Retorno invisivel de sucesso
  return(invisible(TRUE))
}
####
## Fim
#