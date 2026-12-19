#' Busca por pacotes com erros na instalacao
#'
#' @param logFile arquivo log de instalacao
#'
#' @returns relacao de pacotes que nao foram instalados
#' @export
#'
#' @examples
FindInstallPackageErrors <- function(logFile) {
  
  logLines <- readLines(logFile, warn = FALSE)
  
  patterns <- c(
    "installation of package [\"'‘`]([^\"'’`]+)[\"'’`] had non-zero exit status",
    "^ERROR: .* package [\"'‘`]([^\"'’`]+)[\"'’`]",
    "download of package [\"'‘`]([^\"'’`]+)[\"'’`] failed",
    "^\\* removing [\"'‘`].*/([^/\"'’`]+)[\"'’`]$"
  )
  
  failedPackages <- character()
  
  for (pattern in patterns) {
    
    matchedLines <- grep(pattern, logLines, value = TRUE, perl = TRUE)
    
    if (length(matchedLines) > 0) {
      packageNames <- sub(pattern, "\\1", matchedLines, perl = TRUE)
      failedPackages <- c(failedPackages, packageNames)
    }
  }
  
  # Prepara retorno
  failedPackages <- sort(unique(failedPackages))
  
  # Retorna pacotes que falharam na instalacao
  return(failedPackages)
}
####
## Fim
# 