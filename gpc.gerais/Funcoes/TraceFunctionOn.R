#' Trace de funcoes ligado
#'
#' @return
#' @export
#'
#' @examples
TraceFunctionOn <- function(usuario = Sys.info()["user"]){
  
  # Funcoes e objetos em memoria
  objetos <- .GlobalEnv
  projeto <- basename(getwd())
  
  # Funcoes gerais
  funcoesGerais <- dir(
    path = str_c(parSys$DirProjetos, "gpc.gerais/Funcoes"),
    pattern = ".*\\.R$",
    include.dirs = FALSE,
    full.names = FALSE
  ) |> 
    str_remove_all("\\.R$")
  
  # Remove funcoes   
  objetos <- objetos[!objetos %in% funcoesGerais]
  
  # Processa funcoes
  for(objeto in objetos){
    
    # Busca funcao
    funcao <- get(objeto)
    
    # Se nao for funcao
    if(!is.function(funcao)){
      next()
    }
    
    # Ajustes dos tokens de funcao
    tokens <- funcao |> 
      body() |> 
      as.character() 
    
    if(any(str_detect(tokens, "TraceFunction"))){
      break()
    }
    
    # Insere chamadas de trace
    tokensNovaFuncao <- str_replace(
      string = tokens,
      pattern = "^\\{",
      replacement = str_c(
        "TraceFunction(nomeFuncao = '", objeto, "', trace = 'Entrou')"
      )
    ) |> 
      str_replace_all(
        pattern = "return",
        replacement = str_c(
          "TraceFunction(nomeFuncao = '", objeto, "', trace = 'Saiu')\n",
          "return"
        )
      ) |> 
      str_replace_all(
        pattern = "invisible",
        replacement = str_c(
          "TraceFunction(nomeFuncao = '", objeto, "', trace = 'Saiu')\n",
          "invisible"
        )
      )
      
    tokensNovaFuncao <- str_c(
        tokensNovaFuncao, 
        collapse = "\n"
      )
    
    # Aplica novo escopo de funcao
    body(funcao) <- as.call(c(as.name("{"), parse(text = tokensNovaFuncao)))
    
    # Atualiza funcao
    assign(
      x = objeto,
      value = cmpfun(funcao),
      envir = globalenv()
    )
  }
  
  # Se trace nao estava ativo
  if(!traceAtivo){

    # Elimina log de trace
    file.remove(
      str_c(parSys$DirLog, projeto, "/TraceFunction_", usuario, ".log")
    )
    
    # Indica que esta executando trace
    traceAtivo <<- TRUE
    
    # Indica Inicio principal
    TraceFunction(
      nomeFuncao = "_Main",
      trace = "Entrou"
    )
  } 
  
  projeto <- basename(getwd())
  
  # Mensagem de TraceFunction ligado
  Msg(bold(yellow("TraceFunction: ")), bold(green("ON")), "\n", yellow(str_c(parSys$DirLog, projeto)), yellow("/TraceFunction.log"))
  
  # Funcao sem retorno
  invisible()  
}
####
## Fim
#
