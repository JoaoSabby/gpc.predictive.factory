#' Marca a execucao do modelo como concluida com sucesso
#'
#' @details
#' Remove o arquivo RUNNING.lock, quando existir, e cria o arquivo
#' RUN_COMPLETED com informacoes de finalizacao
#'
#' @param runPath Caminho da pasta da execucao do modelo
#'
#' @return Invisivel. Cria o arquivo RUN_COMPLETED
MarkRunCompleted <- function(runPath){
  
  # Define o caminho do arquivo de lock
  lockPath <- file.path(runPath, "_RUNNING.lock")
  
  # Define o caminho do arquivo de conclusao
  completedPath <- file.path(runPath, "_RUN_COMPLETED")
  
  # Verifica se existe o arquivo de lock antes de remover
  if(file.exists(lockPath)){
    
    # Remove o arquivo de lock indicando fim da execucao ativa
    file.remove(lockPath)
  }
  
  mensagem <- str_c(
    "status=completed\n",
    str_c("finalizou=", format(Sys.time(), "%Y-%m-%d %H:%M:%S"))
  )
  
  # Escreve o arquivo de conclusao com timestamp
  writeLines(
    # Conteudo com status e horario de finalizacao
    text = mensagem,
    # Caminho onde o arquivo sera criado
    con = completedPath
  )
  
  cli_alert_success("Processo marcado como completo")
  
  # Retorna sucesso invisivel
  return(invisible(mensagem))
}
####
## Fim
#