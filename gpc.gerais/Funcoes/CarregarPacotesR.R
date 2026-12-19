#' Carregar Pacotes R
#'
#' @param pacotes 
#'
#' @return
#' @export
#'
#' @examples
CarregarPacotesR <- function(pacotes){
  
  # Pacotes ja carregados
  loaded <- stringr::str_remove_all(grep("^package:", search(), value = TRUE), "^package:")
  
  # Pacotes R
  for(pacote in pacotes){
    
    # Se pacote ja estiver carregado
    if(pacote %in% loaded){
      next()
    }
    
    # Pacote sendo carregado
    cat(paste0("\n", crayon::silver("Carregando pacote: "), crayon::silver(pacote), "\n"))
    
    # Se nao possui o pacote instalado
    if(!suppressPackageStartupMessages(require(pacote, character.only = TRUE, quietly = TRUE, warn.conflicts = FALSE))){
      
      # Instala pacote
      suppressPackageStartupMessages(
        expr =  install.packages(
            pkgs = pacote,
            dependencies = TRUE,
            repos = "https://cloud.r-project.org",
            quiet = TRUE,
            type = "source",
            clean = TRUE,
            verbose = FALSE,
            Ncpus = QtdCores(
              maxCores = 8L
            )
          )
      )

      # Carrega pacote
      suppressPackageStartupMessages(
        require(pacote, character.only = TRUE, quietly = TRUE, warn.conflicts = FALSE)
      )
    }
  }
  
  # Funcao sem retorno
  invisible()
}
####
## Fim
#