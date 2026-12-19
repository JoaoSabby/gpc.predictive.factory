#' Consulta logs de trace para geração de dados para diagrama
#'
#' @param dados 
#' @param numeroLinha 
#' @param nivelAnterior 
#' @param retorno 
#'
#' @return
#' @export
#'
#' @examples
GerarDadosDiagramaChamadaFuncoesTrace <- function(dados, numeroLinha = 1, nivelAnterior = 0, retorno = character()){
  
  if(numeroLinha > nrow(dados)){
    return(invisible())
  }
  
  if (dados$Nivel[numeroLinha] > nivelAnterior) {
    
    # print(str_squish(str_c("'(", numeroLinha-1, ") ", dados$Chamada[numeroLinha-1], "' -> '(", numeroLinha, ") ", dados$Chamada[numeroLinha], "'")))
    
    retorno <- str_squish(str_c("'(", numeroLinha-1, ") ", dados$Chamada[numeroLinha-1], "' -> '(", numeroLinha, ") ", dados$Chamada[numeroLinha], "'"))
    
  } else if(dados$Nivel[numeroLinha] < nivelAnterior){
    
    nivelAtual <- dados$Nivel[numeroLinha]
    
    # andar para tras e encontrar o nivel imediatamente anterior ao atual
    if(dados$Nivel[numeroLinha] != 0)
    {
      for (x in (numeroLinha-1):1) {
        
        # print(numeroLinha)
        # print(x)
        # Msg(dados$Nivel[x], " ", dados$Nivel[numeroLinha])
        
        if (dados$Nivel[x] == dados$Nivel[numeroLinha]-1) {
          
          # print(str_squish(str_c("'(", x, ") ", dados$Chamada[x], "' -> '(", numeroLinha, ") ", dados$Chamada[numeroLinha], "'")))
          retorno <- str_squish(str_c("'(", x, ") ", dados$Chamada[x], "' -> '(", numeroLinha, ") ", dados$Chamada[numeroLinha], "'"))
          
          break
        }
        
      }
    }
  }
  
  nivelAnterior <- dados$Nivel[numeroLinha]
  numeroLinha <- numeroLinha + 1
  
  retorno <- str_c(
    retorno, 
    GerarDadosDiagramaChamadaFuncoesTrace(dados, numeroLinha, nivelAnterior, retorno),
    collapse = '\n'
  )
  
  return(retorno)
}