#' Inicializacao da Captura de Pacotes
#' @description Inicia o motor do Rprof em background para rastrear todas as funcoes executadas na memoria.
#' 
#' @param intervalo Tempo de amostragem em segundos (padrao 0.005 para alta precisao).
#' 
#' @return Retorna invisivelmente a string contendo o caminho do arquivo temporario de log.
#' 
#' @examples
#' GetPackagesUsedIni()
#' FuncaoEspecifica
#' GetPackagesUsedFim()
GetPackagesUsedIni <- function(intervalo = 0.005) {
  
  # Define um caminho fixo na pasta temporaria da sessao atual
  arquivoLog <- stringr::str_c(tempdir(), "/profiler_execucao.out")
  
  # Ativa o motor nativo de monitoramento de performance
  Rprof(filename = arquivoLog, interval = intervalo)
  
  # Funcao sem retorno
  invisible()
}
####
## Fim 
#