#' Busca e remove TODAS as tabelas INMEMORY do usuário atual
#' 
#' @return Nada (Invisible).
#' 
DbDropUserMemoryTables <- function(){
  
  # Busca nomes das tabelas que estão com a flag INMEMORY ativada
  tryCatch(
    expr = {
      tabelasMemoria <- dbGetQuery(
        conn = ConexaoDB(), 
        statement = glue::glue("
          SELECT TABLE_NAME 
          FROM USER_TABLES 
          WHERE INMEMORY = 'ENABLED'
                AND TABLE_NAME NOT LIKE 'BIN$%'
          UNION
          SELECT TABLE_NAME 
          FROM USER_PART_TABLES 
          WHERE DEF_INMEMORY = 'ENABLED' 
                AND TABLE_NAME NOT LIKE 'BIN$%'
        ")
      )

      if(nrow(tabelasMemoria) == 0) {
        MsgCyan("Nenhuma tabela INMEMORY encontrada para remoção.")
        return(invisible())
      }
      
      listaParaRemover <- tabelasMemoria$TABLE_NAME
      MsgYellow(glue("Encontradas {length(listaParaRemover)} tabelas INMEMORY. Iniciando limpeza total..."))
      
      # Processa remocao das tabelas
      for (tabela in listaParaRemover){
        
        tryCatch(
          expr = {
            # Remove a tabela (DROP)
            dbRemoveTable(
              conn = ConexaoDB(), 
              name = tabela
            )
            MsgCyan(glue("  [OK] Removida: {tabela}"))
            
          }, error = function(e) {
            warning(glue("  [ERRO] Falha ao remover {tabela}: {e$message}"))
          }
        )
      }
      
      MsgCyan(glue("Limpeza de tabelas em memoria do usuario"))
      
    }, error = function(e) {
      stop(glue("Erro ao listar tabelas INMEMORY: {e$message}"))
    }
  )
  
  # Funcao sem retorno
  return(invisible())
}
####
## Fim
#