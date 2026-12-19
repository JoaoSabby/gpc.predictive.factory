#' Inicia o monitoramento de tempo e memoria com relatorio visual
#'
#' @return Retorno invisivel.
#' 
#' @examples
#' TrackRunStart()
TrackRunStart <- function(){
  
  # Limpeza inicial
  matrizGc <- gc(reset = TRUE, verbose = FALSE, full = TRUE)
  
  usedNcells <- matrizGc["Ncells", "used"] * 56L
  usedVcells <- matrizGc["Vcells", "used"] *  8L
  ramInicio <- usedNcells + usedVcells
   
  horaInicio <- Sys.time()
  
  # Guarda memoria no inicio do processo
  options(
    TrackRun_start_time = horaInicio,
    TrackRun_men_used = ramInicio
  )
  
  dataInicioFormatada <- format(horaInicio, "%d/%m/%Y - %H:%M:%S")
  ramInicialFormatada <- as.character(prettyunits::pretty_bytes(as.numeric(ramInicio)))
  
  relatorioInicio <- stringr::str_c("Data e hora inicio: ", dataInicioFormatada)
  relatorioRamInicial <- stringr::str_c("RAM utilizada: ", ramInicialFormatada)
  
  cli::cli_h1(stringr::str_c("⏱️ ", " TrackRunStart"))
  cli::cli_bullets(
    text = c(
      ">" = relatorioInicio,
      ">" = relatorioRamInicial
    )
  )
  cli::cli_rule()
  
  # Funcao sem visivel
  invisible()
}
####
##
# 