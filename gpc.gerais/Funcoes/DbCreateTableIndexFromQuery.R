#' Cria tabela otimizada para indexacao
#' 
#' @param queryConteudo Objeto dbplyr (lazy query) ou string SQL pura
#' @param nomeTabela String com o nome da tabela 
#' @param cleanTMP Limpar tabelas temporarias, com prefixo "IM_TMP"?
#' @param bindVariables Variaveis de ligacao
#' @param gatherStats Gera estatisticas para otimizador para a nova tabela
#' @param nThreadsInsert Quantidade de threads utilizada no insert
#' 
#' @details
#' bindVariables: A utilização de bind variables é o padrão arquitetural fundamental 
#' para garantir o compartilhamento de cursores na área de memória do Library Cache. 
#' Ao substituir literais por variáveis de ligação, o otimizador reconhece a assinatura 
#' da instrução SQL como idêntica em execuções sucessivas, eliminando a necessidade de 
#' recalcular o plano de execução (Hard Parse) e reduzindo drasticamente o consumo de CPU.
DbCreateTableIndexFromQuery <- function(
    queryConteudo, 
    nomeTabela,
    columnIndex = "SEQUENCIA_CLIENTE",
    bindVariables = data.frame(),
    gatherStats = FALSE,
    nThreadsInsert = 4L,
    cleanTMP = FALSE
){
  
  # Nome da tabela em maiusculo
  nomeTabela <- toupper(nomeTabela)
  
  # Se precisa adicionar "IM_" no inicio do nome da tabela
  if(!stringr::str_detect(nomeTabela, "^IM_")){
    nomeTabela <- glue::glue("IM_{nomeTabela}")
  }
  
  # Colunas finais
  colunasQuery <- toupper(colnames(queryConteudo))
  
  # Inicializa indicando que deve processar a criacao da tabela inmemory
  createTable <- TRUE
  
  # Se a tabela ja existe
  if(dbExistsTable(ConexaoDB(), nomeTabela)){
    # Se sao as mesmas colunas nao precisa recriar a tabela
    if(setequal(toupper(colunasQuery), toupper(dbListFields(ConexaoDB(), nomeTabela)))){
      # Limpa os registros da tabela inmemery
      dbExecute(ConexaoDB(), glue::glue("TRUNCATE TABLE {nomeTabela}"))
      # Indica que nao procisa processar os comandos DDL
      createTable <- FALSE
    } else {
      # Elimina a tabela inmemery para comportar a nova estrutura
      dbExecute(ConexaoDB(), glue::glue("DROP TABLE {nomeTabela} PURGE"))
    }
  }
  
  # Se possui bind variables
  if(nrow(bindVariables) > 0){
    declaracaoBindVariables <- str_c(
      str_c(
        vapply(
          X = names(bindVariables),
          FUN = function(bindName){
            bindColumn <- bindVariables[[bindName]][1L]
            bindType  <- if(is.numeric(bindColumn) || is.integer(bindColumn)) "NUMBER" else "VARCHAR2(256)"
            bindValue <- if(is.numeric(bindColumn) || is.integer(bindColumn)) as.character(bindColumn) else str_c("'", gsub("'", "''", as.character(bindColumn), fixed = TRUE), "'")
            str_c('"', bindName, '"', " ", bindType, " := ", bindValue, ";")
          }, FUN.VALUE = character(1L)
        ),
        collapse = "\n"
      )
    )  
  } else {
    declaracaoBindVariables <- character(1L)
  }
  
  # Mensagem execução 
  processID <- cli::cli_progress_step(
    msg = cli::col_black("Construindo tabela Oracle in-memory {nomeTabela}"),
    msg_done = cli::col_black("Tabela Oracle in-memory {nomeTabela} criada com sucesso"), 
    msg_failed = "Erro ao criar tabela Oracle in-memory {nomeTabela}"
  )
  
  # Se deve criar a tabela
  if(createTable){
    
    # Verifica se possui SEQUENCIA_CLIENTE
    possui_DATA_REFERENCIA   <- ("DATA_REFERENCIA" %in% colunasQuery)
    
    # Verifica se possui DATA_REFERENCIA
    possui_SEQUENCIA_CLIENTE <- ("SEQUENCIA_CLIENTE" %in% colunasQuery)
    
    # Se possui SEQUENCIA_CLIENTE e DATA_REFERENCIA
    if(possui_DATA_REFERENCIA && possui_SEQUENCIA_CLIENTE){
      clausulaParticao <- glue::glue("
      PARTITION BY RANGE (DATA_REFERENCIA) INTERVAL (NUMTOYMINTERVAL(1, 'MONTH'))
        SUBPARTITION BY HASH (SEQUENCIA_CLIENTE) SUBPARTITIONS 16 (
          PARTITION P_INICIAL VALUES LESS THAN (TO_DATE('2000-01-01', 'YYYY-MM-DD'))
        )
    ")
      # Se possui DATA_REFERENCIA
    } else if (possui_DATA_REFERENCIA) {
      clausulaParticao <- glue::glue("
        PARTITION BY RANGE (DATA_REFERENCIA) INTERVAL (NUMTOYMINTERVAL(1, 'MONTH')) (
          PARTITION P_INICIAL VALUES LESS THAN (TO_DATE('2000-01-01', 'YYYY-MM-DD'))
        )
    ")      
      # Se possui SEQUENCIA_CLIENTE 
    } else if(possui_SEQUENCIA_CLIENTE){
      
      # Preparar as tabelas para partition-wise joins
      clausulaParticao <- "PARTITION BY HASH (SEQUENCIA_CLIENTE) PARTITIONS 16"
      
    } else {
      # Inicializa clausula
      clausulaParticao <- character(1L)
    }
    
    # Se precisa extrair o SQL se for objeto dbplyr
    if(!is.character(queryConteudo)) {
      # Renderiza o SQL do dbplyr sem executar
      queryConteudo <- as.character(dbplyr::sql_render(queryConteudo))
    }
    
    # Monta query de criaca da tabela
    queryCreate <- glue::glue("
      DECLARE
        query_create        CLOB;
        {declaracaoBindVariables}
      BEGIN
        query_create := q'[
        
        -- Criacao da tabela 
        CREATE TABLE {nomeTabela} INMEMORY

          -- Compressão Otimizada: Comprime os dados para caber na RAM
          -- Aplica codificacao de dicionario otimizada para minimizar a sobrecarga termica da CPU. O
          -- formato habilita nativamente instrucoes vetoriais SIMD no silicio, permitindo computar os
          -- filtros e agregacoes diretamente sobre os dados, anulando totalmente a fase de descompressao.
          MEMCOMPRESS FOR QUERY LOW
          
          -- Carrega inmemory logo apos a insercao dos registros
          PRIORITY CRITICAL
          
          -- Desativa a compressao de armazenamento fisico, instruindo a engine a gravar as linhas em
          -- formato bruto (row-major). A supressao da compressao em disco previne o consumo redundante
          -- de ciclos de CPU na descompressao fisica antes do processo de pivot para a memoria colunar.
          NOCOMPRESS
          
          -- Desliga o Log de Redo (Backup): Acelera a escrita pois não perde tempo salvando histórico de recuperação.
          -- A diretiva suprime a geracao de registros no Redo Log na execucao do direct path insert.
          -- Ao contornar o redo log buffer, elimina-se o enfileiramento de escrita sequencial em disco,
          -- o que reduz drasticamente o tempo total de materializacao da estrutura fisica temporaria.      
          NOLOGGING
          
          -- Define 0% de espaço livre para updates: Enche o bloco 100% com dados, reduzindo o tamanho total e acelerando a leitura.
          -- O parametro de block space management define que nenhuma area util do bloco sera retida para
          -- operacoes de update. Como o escopo da tabela e estatico e voltado exclusivamente para scans
          -- analiticos na memoria, a fragmentacao intra-bloco geraria consumo inutil de I/O na leitura.
          PCTFREE 0
          
          INITRANS 1
          
          -- Usa CPUs/Threads simultâneas para montar a tabela mais rápido
          -- Habilita o processamento massivamente paralelo para a instrucao DDL acionando o Auto DOP. A
          -- alocacao das threads de gravacao e ajustada dinamicamente aos recursos do servidor e ao
          -- volume do cursor base, prevenindo eventos de espera como o PX Deq Credit por afunilamento
          PARALLEL
          
          -- Adiciona condicionalmente 
          {clausulaParticao}
          
          -- A query de origem para monstar estrutura
          AS SELECT * FROM ({queryConteudo}) WHERE (1 = 0)
        ]';
        
        EXECUTE IMMEDIATE query_create;
      END;  
    ")
    
    # Criacao da estrutura da tabela
    tryCatch(
      expr = dbExecute(
        conn = ConexaoDB(), 
        statement = queryCreate
      ), 
      error = function(erro) {
        stop(glue::glue("
        ERRO FATAL ao criar estrutura:
        {queryCreate}
        ---------------
        {erro$message}"
        ), call. = TRUE)
      }
    )
  }
  
  # DISABLE_PARALLEL_DML 
  queryGravacao <- glue::glue("
    DECLARE
      query_create        CLOB;
      {declaracaoBindVariables}
    BEGIN
      query_create := q'[
        INSERT /*+ APPEND PARALLEL({nomeTabela}, as.integer(nThreadsInsert)) */ 
          INTO {nomeTabela}
          {queryConteudo}
      ]';
      
      EXECUTE IMMEDIATE query_create;
    END;  
 ")
  
  # Insere registros da estrutura da tabela
  tryCatch(
    expr = dbExecute(
      conn = ConexaoDB(), 
      statement = queryGravacao
    ), 
    error = function(erro){
      stop(glue::glue("
        ERRO FATAL ao inserir os registros na tabela inmemory a partir da query de entrada:
        {queryGravacao}
        ---------------
        {erro$message}
      "), call. = TRUE)
    }
  )
  
  # Aplica o comite transacional para consolidar os blocos de carga direta
  dbCommit(ConexaoDB())
  
  # Se deve gerar as estatisticas
  if(gatherStats){
    DbGatherStats(nomeTabela)
  }
  
  # Se limpa temporarias
  if(cleanTMP && !stringr::str_detect(nomeTabela, "^IM_TMP")){
    # Remove tabelas da memoria com prefixo "IM_TMP"
    # Obs. Tabemas IM_TMP são utilizadas como temporarias para compor uma tabela final In-Memory (IM)
    DbCleanTablesMemory(
      prefixoTabelas = "IM_TMP"
    )
  }
  
  # Fim processo
  gc(verbose = FALSE, full = TRUE, reset = TRUE)
  cli::cli_progress_done(processID)
  
  # Retorna sucesso invisiveL
  return(invisible(TRUE))
}
####
## Fim
#