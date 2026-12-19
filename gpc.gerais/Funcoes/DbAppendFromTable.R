#' Insere registros em uma tabela a partir de outra
#' 
#' @param nomeTabelaOrigem String com o nome da tabela de origem
#' @param nomeTabelaDestino String com o nome da tabela para destino
#' @param cleanTMP Limpar tabelas temporarias, com prefixo "IM_TMP"?
#' 
DbAppendFromTable <- function(nomeTabelaOrigem, nomeTabelaDestino, camposIndice, cleanTMP = TRUE){
  
  # Marca o momento do inicio do processo
  iniTime <- Sys.time()
  
  # Se nao informou nomeTabelaOrigem
  if(missing(nomeTabelaOrigem)){
    ErroParametroNaoInformado("nomeTabelaOrigem")
  }
  
  # Se nao informou nomeTabelaDestino
  if(missing(nomeTabelaDestino)){
    ErroParametroNaoInformado("nomeTabelaDestino")
  }
  
  # Nome da tabela em maiusculo
  nomeTabelaOrigem <- str_to_upper(nomeTabelaOrigem)
  nomeTabelaDestino <- str_to_upper(nomeTabelaDestino)
  
  # Execução com Tratamento de Erro
  MsgYellow(glue("Iniciando insercao dos registros da tabela {nomeTabelaOrigem} na tabela {nomeTabelaDestino}..."))
  
  # Se a tabela de destino existe
  existeTabelaDestino <- dbExistsTable(
    conn = ConexaoDB(),
    name = nomeTabelaDestino
  )
  
  # Se existe a tabela de destino
  if(existeTabelaDestino){
    
    # Monta query de insercao da tabela
    queryExecucao <- glue("INSERT /*+ APPEND */ INTO {nomeTabelaDestino} SELECT * FROM {nomeTabelaOrigem} ORDER BY SEQUENCIA_CLIENTE")
  } else {
    
    queryExecucao <- glue(
      "CREATE TABLE {nomeTabelaDestino} NOLOGGING AS SELECT * FROM {nomeTabelaOrigem} ORDER BY SEQUENCIA_CLIENTE"
    )
  }
  
  # Cria tabela e persiste os dados em memoria
  tryCatch(
    expr = dbExecute(
      conn = ConexaoDB(), 
      statement = queryExecucao
    ), 
    error = function(e) {
      stop(glue("ERRO FATAL ao criar ou inserir registros na tabela {nomeTabelaDestino}:\n {e$message}"))
    }
  )
  
  # Comita a insercao
  dbCommit(ConexaoDB())
  
  # Se possui indices
  if(!missing(camposIndice) && !existeTabelaDestino){
    
    # Se possui indices
    if(length(camposIndice) > 0){
      
      # Cria indices
      DbCreateIndex(
        nomeTabela = nomeTabelaDestino, 
        camposIndice = camposIndice
      )
    }
  }
  
  # Se limpa temporarias em memoria
  if(cleanTMP && str_detect(nomeTabelaOrigem, "^IM_TMP")){
    
    # Remove tabelas da memoria com prefixo "IM_TMP"
    # Obs. Tabelas IM_TMP são utilizadas como temporarias para compor uma tabela final In-Memory (IM) ou Fisica
    DbCleanTablesMemory(
      prefixoTabelas = nomeTabelaOrigem
    )
  }
  
  # Tempo total
  totTime <- Sys.time() - iniTime
  
  # Tempo do processamento
  Msg(silver(glue("Tempo total de processamento {round(as.numeric(Sys.time() - iniTime), 2)} {attr(totTime, 'units')}")))
  
  # Retorna sucesso invisiveL
  return(invisible(TRUE))
}
####
## Fim
#
