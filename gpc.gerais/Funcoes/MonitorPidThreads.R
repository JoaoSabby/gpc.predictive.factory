#' Monitora as threads ativas de um PID em Linux
#'
#' Monitora, por amostragem, as threads abertas por um processo Linux a partir
#' de um PID. A funcao coleta uso atual de CPU por thread, RSS atual em MB,
#' maximos observados durante a janela de monitoramento, tempo total de CPU
#' acumulado e tempo de vida estimado da thread.
#'
#' O valor de CPU atual e calculado por delta entre amostras consecutivas,
#' em percentual de um core. Assim, um valor proximo de 100 indica uso
#' aproximado de um core inteiro por aquela thread durante o intervalo.
#'
#' O valor maximo de CPU e memoria retornado e o maximo observado durante esta
#' execucao da funcao, nao um maximo historico do sistema operacional.
#'
#' A funcao usa arquivos em `/proc`, portanto foi desenhada para Linux.
#'
#' @param pid Inteiro positivo. PID do processo a ser monitorado.
#'   O default e `Sys.getpid()`.
#' @param durationSec Numero de segundos a monitorar.
#' @param intervalSec Intervalo entre amostras, em segundos.
#' @param includeFinished Logico. Se `TRUE`, mantem no resultado threads que
#'   desapareceram antes do fim do monitoramento. Se `FALSE`, retorna apenas as
#'   threads ainda visiveis ao final.
#' @param sortBy Nome da coluna usada para ordenar o resultado final.
#'   Opcoes comuns: `"cpuPctCurrent"`, `"cpuPctMaxObserved"`,
#'   `"rssMbCurrent"` e `"activeSecCurrent"`.
#' @param decreasing Logico. Define se a ordenacao final sera decrescente.
#'
#' @return Um `data.frame` com uma linha por thread observada e as colunas:
#' \describe{
#'   \item{pid}{PID do processo monitorado.}
#'   \item{tid}{TID da thread.}
#'   \item{command}{Nome curto da thread conforme `/proc`.}
#'   \item{stateCurrent}{Estado atual da thread na ultima observacao.}
#'   \item{isAliveAtEnd}{Se a thread ainda existia no fim do monitoramento.}
#'   \item{cpuPctCurrent}{Uso atual de CPU na ultima amostra valida.}
#'   \item{cpuPctMaxObserved}{Maior uso de CPU observado durante a janela.}
#'   \item{rssMbCurrent}{RSS atual em MB na ultima observacao.}
#'   \item{rssMbMaxObserved}{Maior RSS observado em MB durante a janela.}
#'   \item{cpuTimeSecCurrent}{Tempo total de CPU acumulado pela thread.}
#'   \item{activeSecCurrent}{Tempo de vida estimado da thread, em segundos.}
#'   \item{threadStartTime}{Horario estimado de inicio da thread.}
#'   \item{firstObservedAt}{Primeiro instante em que a thread foi observada.}
#'   \item{lastObservedAt}{Ultimo instante em que a thread foi observada.}
#' }
#'
#' @details
#' Sobre memoria por thread:
#'
#' Em Linux, o RSS observado por thread deve ser interpretado com cautela,
#' porque memoria e amplamente compartilhada dentro do mesmo processo.
#' Ainda assim, essa medida e util como referencia operacional para detectar
#' crescimento e persistencia de threads ao longo do tempo.
#'
#' Sobre threads persistentes:
#'
#' Alguns backends de paralelismo mantem pools de threads ociosas apos o fim
#' do trabalho. Nesses casos, a thread pode continuar visivel com uso de CPU
#' proximo de zero. Isso nao implica, por si so, em vazamento.
#'
#' @examples
#' \dontrun{
#' monitorTable <- MonitorPidThreads(
#'   pid = Sys.getpid(),
#'   durationSec = 5,
#'   intervalSec = 0.25
#' )
#'
#' print(monitorTable)
#' }
#'
#' @export
MonitorPidThreads <- function(
    pid = Sys.getpid(),
    durationSec = 5,
    intervalSec = 0.5,
    includeFinished = TRUE,
    sortBy = "cpuPctCurrent",
    decreasing = TRUE
) {
  # Valida argumentos basicos
  if (!is.numeric(pid) || length(pid) != 1L || is.na(pid) || pid < 1) {
    stop("`pid` precisa ser um inteiro positivo.", call. = FALSE)
  }
  
  if (!is.numeric(durationSec) || length(durationSec) != 1L || is.na(durationSec) || durationSec <= 0) {
    stop("`durationSec` precisa ser numerico e maior que zero.", call. = FALSE)
  }
  
  if (!is.numeric(intervalSec) || length(intervalSec) != 1L || is.na(intervalSec) || intervalSec <= 0) {
    stop("`intervalSec` precisa ser numerico e maior que zero.", call. = FALSE)
  }
  
  pid <- as.integer(pid)
  
  if (.Platform$OS.type != "unix") {
    stop("MonitorPidThreads() foi desenhada para Linux/Unix com /proc.", call. = FALSE)
  }
  
  procDir <- file.path("/proc", pid)
  
  if (!dir.exists(procDir)) {
    stop("PID nao encontrado em /proc.", call. = FALSE)
  }
  
  # Le o clock tick do kernel
  ReadClockTicks <- function() {
    output <- suppressWarnings(system2("getconf", "CLK_TCK", stdout = TRUE, stderr = FALSE))
    value <- suppressWarnings(as.integer(output[[1]]))
    
    if (length(value) != 1L || is.na(value) || value <= 0L) {
      stop("Nao foi possivel obter CLK_TCK via getconf.", call. = FALSE)
    }
    
    value
  }
  
  # Le o tamanho de pagina em bytes
  ReadPageSizeBytes <- function() {
    output <- suppressWarnings(system2("getconf", "PAGESIZE", stdout = TRUE, stderr = FALSE))
    value <- suppressWarnings(as.numeric(output[[1]]))
    
    if (length(value) != 1L || is.na(value) || value <= 0) {
      stop("Nao foi possivel obter PAGESIZE via getconf.", call. = FALSE)
    }
    
    as_tibble(value)
  }
  
  # Le o btime do kernel em /proc/stat
  ReadBootTimeSec <- function() {
    statLines <- readLines("/proc/stat", warn = FALSE)
    bootLine <- grep("^btime\\s+", statLines, value = TRUE)
    
    if (length(bootLine) != 1L) {
      stop("Nao foi possivel localizar `btime` em /proc/stat.", call. = FALSE)
    }
    
    value <- suppressWarnings(as.numeric(sub("^btime\\s+", "", bootLine)))
    
    if (is.na(value) || value <= 0) {
      stop("Nao foi possivel interpretar `btime` em /proc/stat.", call. = FALSE)
    }
    
    value
  }
  
  # Faz o parse de uma linha de /proc/<pid>/task/<tid>/stat
  ParseThreadStatLine <- function(statLine) {
    leftParenPos <- regexpr("\\(", statLine)[1]
    rightParenPos <- tail(gregexpr("\\)", statLine)[[1]], 1)
    
    if (leftParenPos < 1L || rightParenPos < 1L || rightParenPos <= leftParenPos) {
      stop("Falha ao interpretar linha de stat da thread.", call. = FALSE)
    }
    
    tidText <- trimws(substr(statLine, 1L, leftParenPos - 1L))
    commandText <- substr(statLine, leftParenPos + 1L, rightParenPos - 1L)
    tailText <- trimws(substr(statLine, rightParenPos + 1L, nchar(statLine)))
    
    tailFields <- strsplit(tailText, "\\s+")[[1]]
    
    if (length(tailFields) < 21L) {
      stop("Linha de stat da thread com campos insuficientes.", call. = FALSE)
    }
    
    stateCurrent <- tailFields[[1]]
    utimeTicks <- suppressWarnings(as.numeric(tailFields[[11]]))
    stimeTicks <- suppressWarnings(as.numeric(tailFields[[12]]))
    startTimeTicks <- suppressWarnings(as.numeric(tailFields[[19]]))
    rssPages <- suppressWarnings(as.numeric(tailFields[[21]]))
    
    if (any(is.na(c(utimeTicks, stimeTicks, startTimeTicks, rssPages)))) {
      stop("Falha ao converter campos numericos de stat da thread.", call. = FALSE)
    }
    
    list(
      tid = as.integer(tidText),
      command = commandText,
      stateCurrent = stateCurrent,
      utimeTicks = utimeTicks,
      stimeTicks = stimeTicks,
      totalTicks = utimeTicks + stimeTicks,
      startTimeTicks = startTimeTicks,
      rssPages = rssPages
    )
  }
  
  # Le o snapshot atual de todas as threads do PID
  ReadThreadSnapshot <- function(targetPid, pageSizeBytes, bootTimeSec, clockTicks) {
    taskDir <- file.path("/proc", targetPid, "task")
    
    if (!dir.exists(taskDir)) {
      return(data.frame())
    }
    
    threadIds <- list.files(taskDir, full.names = FALSE)
    
    if (length(threadIds) == 0L) {
      return(data.frame())
    }
    
    snapshotList <- vector(mode = "list", length = length(threadIds))
    filledCount <- 0L
    
    for (threadId in threadIds) {
      statPath <- file.path(taskDir, threadId, "stat")
      
      if (!file.exists(statPath)) {
        next
      }
      
      statLine <- tryCatch(
        readLines(statPath, n = 1L, warn = FALSE),
        error = function(e) NULL
      )
      
      if (is.null(statLine) || length(statLine) != 1L) {
        next
      }
      
      parsed <- tryCatch(
        ParseThreadStatLine(statLine),
        error = function(e) NULL
      )
      
      if (is.null(parsed)) {
        next
      }
      
      filledCount <- filledCount + 1L
      threadStartSec <- bootTimeSec + (parsed$startTimeTicks / clockTicks)
      rssMbCurrent <- (parsed$rssPages * pageSizeBytes) / (1024^2)
      
      snapshotList[[filledCount]] <- data.frame(
        pid = as.integer(targetPid),
        tid = as.integer(parsed$tid),
        command = as.character(parsed$command),
        stateCurrent = as.character(parsed$stateCurrent),
        totalTicks = as.numeric(parsed$totalTicks),
        startTimeTicks = as.numeric(parsed$startTimeTicks),
        threadStartSec = as.numeric(threadStartSec),
        threadStartTime = as.POSIXct(threadStartSec, origin = "1970-01-01"),
        cpuTimeSecCurrent = as.numeric(parsed$totalTicks / clockTicks),
        rssMbCurrent = as.numeric(rssMbCurrent),
        stringsAsFactors = FALSE
      )
    }
    
    if (filledCount == 0L) {
      return(data.frame())
    }
    
    do.call(rbind, snapshotList[seq_len(filledCount)])
  }
  
  # Atualiza os maximos observados de CPU e memoria
  UpdateThreadHistory <- function(historyList, currentSnapshot, previousSnapshot, currentTimeSec, previousTimeSec, clockTicks) {
    currentIds <- as.character(currentSnapshot$tid)
    
    previousIndex <- integer(0)
    if (!is.null(previousSnapshot) && nrow(previousSnapshot) > 0L) {
      previousIndex <- match(currentSnapshot$tid, previousSnapshot$tid)
    }
    
    deltaSec <- if (is.null(previousTimeSec)) NA_real_ else currentTimeSec - previousTimeSec
    
    for (rowIdx in seq_len(nrow(currentSnapshot))) {
      tidKey <- currentIds[[rowIdx]]
      currentRow <- currentSnapshot[rowIdx, , drop = FALSE]
      
      cpuPctCurrent <- NA_real_
      
      if (!is.null(previousSnapshot) &&
          length(previousIndex) >= rowIdx &&
          !is.na(previousIndex[[rowIdx]]) &&
          is.finite(deltaSec) &&
          deltaSec > 0) {
        previousRow <- previousSnapshot[previousIndex[[rowIdx]], , drop = FALSE]
        deltaTicks <- currentRow$totalTicks - previousRow$totalTicks
        cpuPctCurrent <- (deltaTicks / clockTicks) / deltaSec * 100
      }
      
      activeSecCurrent <- max(0, currentTimeSec - currentRow$threadStartSec)
      
      if (is.null(historyList[[tidKey]])) {
        historyList[[tidKey]] <- list(
          pid = currentRow$pid,
          tid = currentRow$tid,
          command = currentRow$command,
          stateCurrent = currentRow$stateCurrent,
          isAliveAtEnd = TRUE,
          cpuPctCurrent = cpuPctCurrent,
          cpuPctMaxObserved = if (is.na(cpuPctCurrent)) NA_real_ else cpuPctCurrent,
          rssMbCurrent = currentRow$rssMbCurrent,
          rssMbMaxObserved = currentRow$rssMbCurrent,
          cpuTimeSecCurrent = currentRow$cpuTimeSecCurrent,
          activeSecCurrent = activeSecCurrent,
          threadStartTime = currentRow$threadStartTime,
          firstObservedAt = as.POSIXct(currentTimeSec, origin = "1970-01-01"),
          lastObservedAt = as.POSIXct(currentTimeSec, origin = "1970-01-01")
        )
      } else {
        existing <- historyList[[tidKey]]
        
        existing$command <- currentRow$command
        existing$stateCurrent <- currentRow$stateCurrent
        existing$isAliveAtEnd <- TRUE
        existing$cpuPctCurrent <- cpuPctCurrent
        existing$rssMbCurrent <- currentRow$rssMbCurrent
        existing$cpuTimeSecCurrent <- currentRow$cpuTimeSecCurrent
        existing$activeSecCurrent <- activeSecCurrent
        existing$lastObservedAt <- as.POSIXct(currentTimeSec, origin = "1970-01-01")
        
        if (!is.na(cpuPctCurrent)) {
          if (is.na(existing$cpuPctMaxObserved)) {
            existing$cpuPctMaxObserved <- cpuPctCurrent
          } else {
            existing$cpuPctMaxObserved <- max(existing$cpuPctMaxObserved, cpuPctCurrent)
          }
        }
        
        existing$rssMbMaxObserved <- max(existing$rssMbMaxObserved, currentRow$rssMbCurrent)
        
        historyList[[tidKey]] <- existing
      }
    }
    
    # Marca como finalizadas as threads vistas anteriormente e ausentes agora
    if (!is.null(previousSnapshot) && nrow(previousSnapshot) > 0L) {
      previousIds <- as.character(previousSnapshot$tid)
      vanishedIds <- setdiff(previousIds, currentIds)
      
      if (length(vanishedIds) > 0L) {
        for (tidKey in vanishedIds) {
          if (!is.null(historyList[[tidKey]])) {
            historyList[[tidKey]]$isAliveAtEnd <- FALSE
          }
        }
      }
    }
    
    historyList
  }
  
  # Converte segundos em uma string amigavel
  FormatDuration <- function(secondsValue) {
    totalSec <- as.integer(round(secondsValue))
    
    daysValue <- totalSec %/% 86400L
    remAfterDays <- totalSec %% 86400L
    hoursValue <- remAfterDays %/% 3600L
    remAfterHours <- remAfterDays %% 3600L
    minutesValue <- remAfterHours %/% 60L
    secValue <- remAfterHours %% 60L
    
    paste0(
      daysValue, "d ",
      sprintf("%02d", hoursValue), ":",
      sprintf("%02d", minutesValue), ":",
      sprintf("%02d", secValue)
    )
  }
  
  clockTicks <- ReadClockTicks()
  pageSizeBytes <- ReadPageSizeBytes()
  bootTimeSec <- ReadBootTimeSec()
  
  historyList <- list()
  previousSnapshot <- NULL
  previousTimeSec <- NULL
  
  monitorStartSec <- as.numeric(Sys.time())
  monitorEndSec <- monitorStartSec + durationSec
  
  repeat {
    currentTimeSec <- as.numeric(Sys.time())
    
    if (!dir.exists(procDir)) {
      break
    }
    
    currentSnapshot <- ReadThreadSnapshot(
      targetPid = pid,
      pageSizeBytes = pageSizeBytes,
      bootTimeSec = bootTimeSec,
      clockTicks = clockTicks
    )
    
    if (nrow(currentSnapshot) > 0L) {
      historyList <- UpdateThreadHistory(
        historyList = historyList,
        currentSnapshot = currentSnapshot,
        previousSnapshot = previousSnapshot,
        currentTimeSec = currentTimeSec,
        previousTimeSec = previousTimeSec,
        clockTicks = clockTicks
      )
    }
    
    previousSnapshot <- currentSnapshot
    previousTimeSec <- currentTimeSec
    
    if (currentTimeSec >= monitorEndSec) {
      break
    }
    
    sleepSec <- min(intervalSec, max(0, monitorEndSec - as.numeric(Sys.time())))
    
    if (sleepSec <= 0) {
      break
    }
    
    Sys.sleep(sleepSec)
  }
  
  if (length(historyList) == 0L) {
    return(data.frame())
  }
  
  resultTable <- do.call(
    rbind,
    lapply(historyList, function(item) {
      data.frame(
        pid = as.integer(item$pid),
        tid = as.integer(item$tid),
        command = as.character(item$command),
        stateCurrent = as.character(item$stateCurrent),
        isAliveAtEnd = as.logical(item$isAliveAtEnd),
        cpuPctCurrent = as.numeric(item$cpuPctCurrent),
        cpuPctMaxObserved = as.numeric(item$cpuPctMaxObserved),
        rssMbCurrent = as.numeric(item$rssMbCurrent),
        rssMbMaxObserved = as.numeric(item$rssMbMaxObserved),
        cpuTimeSecCurrent = as.numeric(item$cpuTimeSecCurrent),
        activeSecCurrent = as.numeric(item$activeSecCurrent),
        activeTimeFormatted = FormatDuration(item$activeSecCurrent),
        threadStartTime = as.POSIXct(item$threadStartTime, origin = "1970-01-01"),
        firstObservedAt = as.POSIXct(item$firstObservedAt, origin = "1970-01-01"),
        lastObservedAt = as.POSIXct(item$lastObservedAt, origin = "1970-01-01"),
        stringsAsFactors = FALSE
      )
    })
  )
  
  if (!includeFinished) {
    resultTable <- resultTable[resultTable$isAliveAtEnd, , drop = FALSE]
  }
  
  if (nrow(resultTable) == 0L) {
    return(resultTable)
  }
  
  if (!sortBy %in% names(resultTable)) {
    stop("`sortBy` precisa ser uma coluna existente do resultado.", call. = FALSE)
  }
  
  orderIndex <- order(resultTable[[sortBy]], decreasing = decreasing, na.last = TRUE)
  rownames(resultTable) <- NULL
  resultTable <- resultTable[orderIndex, , drop = FALSE]
  rownames(resultTable) <- NULL
  
  as_tibble(resultTable)
}
####
## Fim
# 