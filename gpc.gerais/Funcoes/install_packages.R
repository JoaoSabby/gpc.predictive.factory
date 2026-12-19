#' Instalacao de pacotes em niveis
#'
#' @param pkgs 
#' @param makevars 
#' @param lib 
#' @param repos 
#'
#' @returns
#' @export
#'
#' @examples
install_packages <- function(
    pkgs,
    lib   = .libPaths()[1L],
    repos = getOption("repos")
){
  
  pkgs = "fs"
  
  # Processa paconte em pacotes
  for(pkg in pkgs){
    
    # Se consegui carregar o pacote
    if(!("try-error" %in% class(try(library(pkg, character.only = TRUE), silent = TRUE)))){
      
      detach(paste0("package:", pkg), unload = TRUE, force = TRUE, character.only = TRUE)
      
      next()
    }    
    
    print(pkg)
    
    for(level in 1:4){
      
      print(level)
      
      Sys.setenv(R_MAKEVARS_LEVEL = level)
      try(
        expr = install.packages(
          pkgs = pkg,
          type = "source",
          repos = "https://cloud.r-project.org",
          lib = "/opt/hpc/R/library/4.6.1",
          dependencies = TRUE,
          clean = TRUE,
          verbose = FALSE,
          quiet = TRUE,
          Ncpus = 1L,
          INSTALL_opts = c(
            "--preclean",
            "--byte-compile",
            "--no-multiarch"
          )
        ),
        silent = TRUE
      )
      
      # Se consegui carregar o pacote
      if(!("try-error" %in% class(try(library(pkg, character.only = TRUE), silent = TRUE)))){
        
        detach(paste0("package:", pkg), unload = TRUE, force = TRUE, character.only = TRUE)
        
        break()
      }
    }
  }
  
  
  # Caminho do Rscript da propria instalacao, usado na validacao em sessao filha limpa
  rscript <- file.path(R.home("bin"), "Rscript")
  
  # Testa o carregamento do pacote em processo separado e retorna TRUE em caso de sucesso
  valida_carga <- function(pkg, lib) {
    expr   <- sprintf("suppressPackageStartupMessages(library('%s', lib.loc='%s'))", pkg, lib)
    status <- suppressWarnings(
      system2(rscript, c("--vanilla", "-e", shQuote(expr)), stdout = FALSE, stderr = FALSE))
    identical(status, 0L)
  }
  
  resultado <- data.frame(
    pacote   = character(0), 
    perfil = character(0),
    sucesso  = logical(0),   
    tentativas = integer(0),
    stringsAsFactors = FALSE
  )
  
  for(pkg in pkgs){
    
    venceu     <- NA_character_
    tentativas <- 0L
    
    for(mk in makevars){
      
      tentativas <- tentativas + 1L
      if (!quiet) message(sprintf("[cascata] %s : tentativa %d com %s",
                                  pkg, tentativas, basename(mk)))
      
      # Aponta o Makevars da tentativa corrente para o processo de instalacao
      Sys.setenv(R_MAKEVARS_USER = mk)
      
      # Remove instalacao parcial anterior para impedir contaminacao entre tentativas
      suppressWarnings(try(utils::remove.packages(pkg, lib = lib), silent = TRUE))
      
      # Instala com preclean para garantir recompilacao integral sob o novo perfil.
      # install.packages nao lanca erro em falha de compilacao, por isso o resultado e
      # verificado pela validacao de carga em sessao filha
      tryCatch(
        
        utils::install.packages(pkg, lib = lib, repos = repos, quiet = quiet,
                                INSTALL_opts = "--preclean"),
        error = function(e) invisible(NULL)
      )
      
      # Considera a tentativa vencedora somente se o pacote instala e carrega
      if(length(find.package(pkg, lib.loc = lib, quiet = TRUE)) > 0L && valida_carga(pkg, lib)){
        
        venceu <- basename(mk)
        
        break()
      }
    }
    
    if(!quiet){
      
      if(is.na(venceu)) {
        message(sprintf("[cascata] %s : FALHOU em todos os perfis", pkg))
      } else {
        message(sprintf("[cascata] %s : instalado com %s", pkg, venceu))
      }	
    }
    
    resultado <- rbind(resultado, data.frame(
      pacote = pkg, perfil = ifelse(is.na(venceu), "nenhum", venceu),
      sucesso = !is.na(venceu), tentativas = tentativas,
      stringsAsFactors = FALSE
    ))
  }
  
  # Registra em disco o mapa pacote-perfil para auditoria e reinstalacoes futuras
  log_path <- file.path(Sys.getenv("DirLog", tempdir()), "sby_install_cascade.csv")
  
  try(utils::write.csv(resultado, log_path, row.names = FALSE), silent = TRUE)
  
  invisible(resultado)
}
####
## Fim
# 