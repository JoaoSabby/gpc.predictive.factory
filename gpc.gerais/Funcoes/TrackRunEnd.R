#' Finaliza o monitoramento e exibe o relatorio de tempo e memoria
#'
#' @return Retorno invisivel
#' 
#' @examples
#' TrackRunEnd()
TrackRunEnd <- function(){
  
  horaFim <- Sys.time()
  ramFim <- as.numeric(lobstr::mem_used())
  matrizGc <- gc(reset = FALSE)
  
  horaInicio <- getOption("TrackRun_start_time")
  ramInicio <- getOption("TrackRun_men_used")
  
  tempoDecorrido <- as.numeric(difftime(horaFim, horaInicio, units = "secs"))
  tempoFormatado <- prettyunits::pretty_sec(tempoDecorrido)
  
  diferencaRamBytes <- as.numeric(ramFim) - as.numeric(ramInicio)
  
  picoRamBytes <- sum(matrizGc[, 6L])
  
  picoNcells <- matrizGc["Ncells", "max used"] * 56L
  picoVcells <- matrizGc["Vcells", "max used"] *  8L
  picoRamBytes <- picoNcells + picoVcells
  
  diferencaRamPico <- as.numeric(picoRamBytes) - as.numeric(ramInicio)
  
  ramInicialFormatada <- as.character(prettyunits::pretty_bytes(as.numeric(ramInicio)))
  ramFinalFormatada <- as.character(prettyunits::pretty_bytes(as.numeric(ramFim)))
  ramDiferencaFormatada <- as.character(prettyunits::pretty_bytes(diferencaRamBytes))
  picoRamFormatado <- as.character(prettyunits::pretty_bytes(picoRamBytes))
  ramDiferencaPicoFormatada <- as.character(prettyunits::pretty_bytes(diferencaRamPico))
  
  dataInicioFormatada <- format(horaInicio, "%Y-%m-%d %H:%M:%S")
  dataFimFormatada <- format(horaFim, "%Y-%m-%d %H:%M:%S")
  
  relatorioInicio <- stringr::str_c("Data e hora inicio: ", dataInicioFormatada)
  relatorioFim <- stringr::str_c("Data e hora fim: ", dataFimFormatada)
  relatorioRamInicial <- stringr::str_c("RAM Inicial: ", ramInicialFormatada)
  relatorioRamFinal <- stringr::str_c("RAM Final: ", ramFinalFormatada)
  relatorioTempo <- stringr::str_c("{.strong Tempo de execução: ", cli::col_br_yellow(tempoFormatado), "}")
  relatorioRamDiferenca <- stringr::str_c("{.strong Diferenca de RAM: ", cli::col_cyan(ramDiferencaFormatada), "}")
  relatorioPicoRam <- stringr::str_c("{.strong Pico de RAM na execução: ", cli::col_cyan(picoRamFormatado), "}")
  relatorioPicoRamDiferenca <- stringr::str_c("{.strong Diferenca entre Pico de RAM e RAM Inicial: ", cli::col_br_white(cli::col_cyan(ramDiferencaPicoFormatada)), "}")
  
  cli::cli_h1(c("🏁 ", " TrackRunEnd"))
  cli::cli_bullets(
    text = c(
      "i" = relatorioInicio,
      "i" = relatorioRamInicial,
      ">" = relatorioFim,
      ">" = relatorioRamFinal,
      "!" = relatorioTempo,
      "!" = relatorioRamDiferenca,
      "!" = relatorioPicoRam,
      "!" = relatorioPicoRamDiferenca
    )
  )
  cli::cli_rule()
  
  # Limpa variavels da memoria
  options(
    TrackRun_start_time = NULL,
    TrackRun_men_used = NULL
  )
  
  resultados <- tibble::tibble(
    Inicio = horaInicio,
    Fim = horaFim,
    RamInicial = ramInicio,
    RamFinal = ramFim,
    Segundos = tempoDecorrido,
    RamDiferenca = diferencaRamBytes,
    PicoRam = picoRamBytes,
    PicoRamDiferenca = diferencaRamPico
  )
    
  # Retorna resultados sem exibir
  return(invisible(resultados))
}
####
##
# 