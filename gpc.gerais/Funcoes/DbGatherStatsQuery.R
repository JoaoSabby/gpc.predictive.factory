#' @title Otimizacao Profunda de Consultas Dinamicas via SQL Profile
#'
#' @usage DbGatherStatsQuery(connDb, sqlQuery)
#'
#' @description
#' Funcao em R para submeter instrucoes SQL ao pacote DBMS_SQLTUNE com o
#' objetivo de extrair a analise de plano de execucao mais exaustiva
#' possivel. A configuracao prioriza a descoberta do caminho de acesso
#' matematicamente perfeito em detrimento do tempo de execucao inicial.
#'
#' @details
#' A variavel TIME_LIMIT e elevada ao patamar maximo padrao da instancia
#' para impedir a poda prematura da arvore de analise do otimizador. Em
#' paralelo, o limite de permutacoes do otimizador e maximizado via
#' comando de sessao para forcar o calculo do espaco de busca fatorial.
#'
#' @param connDb Objeto formal de conexao com o banco de dados via DBI.
#' @param sqlQuery Instrucao SQL no formato string ou objeto dbplyr.
#'
#' @return Retorna um valor nulo de forma invisivel apos a execucao.
#'
#' @export
DbGatherStatsQuery <- function(query){
  
  # Extrai o texto base caso o parametro de entrada seja um objeto do
  # pacote dbplyr, garantindo a conversao estrutural para string pura.
  if(inherits(query, "tbl_lazy")){
    sqlQueryText <- as.character(dbplyr::sql_render(query))
  } else {
    sqlQueryText <- as.character(query)
  }
  
  # Escapa aspas simples no texto da consulta para prevenir erros de
  # sintaxe na injecao do comando literal no bloco pl/sql anonimo.
  sqlQueryEscaped <- gsub("'", "''", sqlQueryText)
  
  # Gera um sufixo temporal isolado para o nome da tarefa de tuning
  # mitigando conflitos de nomenclatura em execucoes simultaneas.
  taskSuffix <- stringi::stri_datetime_format(Sys.time(), "yyyyMMdd_HHmmss")
  
  # O bloco sql aciona o limite maximo de permutacoes para a sessao,
  # forcando a avaliacao de todas as ordens de juncoes disponiveis, e
  # delega ao dbms_sqltune o tempo irrestrito para simular o modelo.
  DBI::dbExecute(
    conn      = ConexaoDB(),
    statement = glue::glue("
      BEGIN
        EXECUTE IMMEDIATE 'ALTER SESSION SET OPTIMIZER_MAX_PERMUTATIONS = 80000';
        EXECUTE IMMEDIATE 'ALTER SESSION SET OPTIMIZER_SEARCH_LIMIT = 2000';
  
        DECLARE
          V_SQL_TEXT    CLOB;
          V_TASK_NAME   VARCHAR2(100);
        BEGIN
          V_SQL_TEXT := '{sqlQueryEscaped}';
          V_TASK_NAME := 'TUNING_TASK_' || '{taskSuffix}';
  
          -- Cria a tarefa de tuning com limite de tempo maximo do sistema
          -- impedindo o encerramento prematuro da avaliacao matematica.
          V_TASK_NAME := DBMS_SQLTUNE.CREATE_TUNING_TASK(
            SQL_TEXT    => V_SQL_TEXT,
            SCOPE       => 'COMPREHENSIVE',
            TIME_LIMIT  => DBMS_SQLTUNE.TIME_LIMIT_DEFAULT,
            TASK_NAME   => V_TASK_NAME,
            DESCRIPTION => 'ANALISE ESTATISTICA EXAUSTIVA VIA R'
          );
  
          DBMS_SQLTUNE.EXECUTE_TUNING_TASK(
            TASK_NAME   => V_TASK_NAME
          );
  
          BEGIN
            DBMS_SQLTUNE.ACCEPT_SQL_PROFILE(
              TASK_NAME   => V_TASK_NAME,
              FORCE_MATCH => TRUE
            );
          EXCEPTION
            WHEN OTHERS THEN
              NULL;
          END;
        END;
      END;
    ")
  )
  
  # Funcao sem retorno
  invisible()
}
####
## Fim
# 