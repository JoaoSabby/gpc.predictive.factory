#' Captura parametros de chamada
#'
#' @return
#' @export
#'
#' @examples
TerminalCapturaParamentros <- function(){
  
  # Atribuicoes de variaveis
  for(variavel in commandArgs(trailingOnly=TRUE)){

    # Quebra parametro para criar variavel
    variavelConteudo <- str_split(
      string = variavel,
      pattern = "=",
      simplify = TRUE
    ) |> 
      as.character()
    
    # Ajusta conteudo
    conteudo <- variavelConteudo[2] |> 
      str_split(
        pattern = ",",
        simplify = TRUE
      ) |> 
      as.character() |> 
      na_if("NA") 
    
    # Testa tipo da variavel
    if(VerificarTipoPrimario(conteudo) == "numeric"){
      conteudo %<>% 
        as.numeric()
    } else if(VerificarTipoPrimario(conteudo) == "integer"){
      conteudo %<>% 
        as.integer()
    } else if(any(c("TRUE", "FALSE") %in% conteudo)){
      conteudo %<>% 
        as.logical()
    } else if(length(na.omit(ymd(conteudo))) > 0){
      conteudo %<>% 
        ymd()
    }
    
    # Cria variavel
    assign(
      x = variavelConteudo[1],
      value = conteudo,
      envir = .GlobalEnv
    )
  }
  
  # Funcao sem retorno
  invisible()
}
####
## Fim
#
