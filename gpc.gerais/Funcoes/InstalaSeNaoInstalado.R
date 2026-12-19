#' Instala se nao estiver instalado
#'
#' @param pacotes 
#'
#' @return
#' @export
#'
#' @examples
InstalaSeNaoInstalado <- function(pacotes) {
  
  # Pacotes R
  for(pacote in pacotes){
    
    # Se nao possui o pacote instalado
    if(!pacote %in%  installed.packages()[,1]){
      # Instala pacote
      install.packages(
        pkgs = pacote,
        dependencies = TRUE,
        repos = "https://cloud.r-project.org",
        quiet = TRUE,
        type = "source"
      )
    }
  }
}

####
## Fim
#