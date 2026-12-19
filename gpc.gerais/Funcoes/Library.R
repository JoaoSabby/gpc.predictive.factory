#' Carregamento Silencioso de Pacotes
#' 
#' @description Configura o fuso horario do sistema para evitar o alerta de 
#' RTC e carrega pacotes silenciosamente usando p_load.
#' 
#' @param ... Nomes dos pacotes a serem carregados, separados por virgula.
#' 
#' @return Oculta a saida do console e retorna invisivelmente o resultado da captura.
#' 
#' @examples
#' Library(targets, dbplyr, future)
Library <- function(...){
  
  # Ajusta o fuso horario do sistema para evitar consulta ao SO
  Sys.setenv(TZ = "America/Sao_Paulo")
  
  # Carrega o gerenciador de pacotes
  library(pacman, warn.conflicts = FALSE, quietly = FALSE)
  
  # Captura a saida de sistema para ocultar warnings persistentes
  carregamentoPacotes <- capture.output(p_load(...), type = "message")
  
  # Retorna avisos e mensagens sem exibir
  invisible(carregamentoPacotes)
}
####
## Fim 
#