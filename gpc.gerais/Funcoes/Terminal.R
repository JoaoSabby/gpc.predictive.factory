#' Chama script R por terminal
#'
#' @param projeto 
#' @param script 
#' @param ... 
#'
#' @return
#' @export
#'
#' @examples
Terminal <- function(projeto, script, ...){
  
  argumentos <- list(...) 
  
  # Busca parametros
  parametros <- argumentos |> 
    lapply(
      FUN = function(parametro){
        parametro |> 
          as.character() |> 
          coalesce("NA") |> 
          str_c(., collapse = ",")
      }
    )
  
  print(parametros)
  
  # Indica que tem trace ativo
  if(traceAtivo){
    parametros <- c(parametros, "traceAtivo" = TRUE)
  } else {
    parametros <- c(parametros, "traceAtivo" = FALSE)
  }
  
  # Script de comando
  comando <- str_c(
    "Rscript --vanilla ",
    parSys$DirProjetos,
    projeto, "/Sources/",
    script,
    ".R ",
    str_c(names(parametros), "=", parametros, collapse = " ")
  ) 
  
  print(comando)
  
  # Se faz trace
  if(traceAtivo){
    # Chamada por terminal 
    TraceFunction(
      nomeFuncao = script,
      trace = "Entrou"
    )
  }
  
  # Chamada por terminal
  system(
    command = comando
  )
  
  # Se faz trace
  if(traceAtivo){
    # Chamada por terminal 
    TraceFunction(
      nomeFuncao = script,
      trace = "Saiu"
    )
  }
  
  # Funcao sem retorno
  invisible()
}
#### 
## Fim
#
