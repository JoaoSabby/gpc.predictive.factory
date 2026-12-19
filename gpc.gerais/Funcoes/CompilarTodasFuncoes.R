#' Compilador em Lote Otimizado das funcoes R
#' 
#' @description Busca funcoes em um ambiente e as compila utilizando lapply para otimizacao de memoria e codigo mais limpo
#' 
#' @param ambiente O ambiente de memoria alvo para a busca. O padrao e o .GlobalEnv
#' 
#' @return Retorna invisivelmente um vetor de texto com os nomes das funcoes que foram compiladas
#' 
#' @examples
#' funcoesOtimizadas <- CompilarTodasFuncoesApply()
CompilarTodasFuncoes <- function(ambiente = .GlobalEnv){
  
  # Carrega o pacote nativo do motor
  library(compiler)
  
  # Captura o nome de todos os objetos no ambiente especificado
  nomesObjetos <- ls(envir = ambiente)
  
  # Aplica a logica sobre cada nome, delegando a gestao de memoria ao lapply
  listaProcessada <- lapply(
    X = nomesObjetos, 
    FUN = function(nomeAtual){
      
      objetoAtual <- get(nomeAtual, envir = ambiente)
      
      if (is.function(objetoAtual)){
        
        # Compila com otimizacao maxima e sobrescreve no ambiente
        funcaoOtimizada <- cmpfun(f = objetoAtual, options = list(optimize = 3))
        assign(x = nomeAtual, value = funcaoOtimizada, envir = ambiente)
        
        return(nomeAtual)
      }
      
      return(NULL)
    }
  )
  
  # Achata a lista resultante removendo os elementos nulos
  vetorNomesCompilados <- unlist(listaProcessada)
  
  # Atribui o vetor a um objeto final antes do retorno
  resultadoProcessamento <- vetorNomesCompilados
  
  # Funcao sem comentario visivel
  invisible(resultadoProcessamento)
}
####
## Fim 
#