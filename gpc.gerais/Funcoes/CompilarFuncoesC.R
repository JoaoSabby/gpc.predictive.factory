#' Compila funcoes em C
#'
#' @return
#' @export
#'
#' @examples
CompilarFuncoesC <- function(){
  
  # Funcoes em C
  funcoesC <- dir(
    path = str_c(parSys$DirProjetos, "gpc.gerais/Funcoes"),
    pattern = "\\.cpp$",
    full.names = TRUE
  ) |> 
    append(
      values = dir(
        path = str_c(getwd(), "/Funcoes"),
        pattern = "\\.cpp$",
        full.names = TRUE
      ) 
    )
  
  # Se possui funcoes C para compilar
  if(length(funcoesC) > 0){
    # Compila funcoes em C
    for(funcaoC in funcoesC){
      invisible(capture.output(try(
        sourceCpp(funcaoC, cacheDir = Sys.getenv("TMPDIR"), showOutput = FALSE
      ), silent = TRUE)))
    }
  }
  
  # Funcao sem retorno
  invisible()
}
####
## Fim
#
