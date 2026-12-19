#' Converte matrix para matriz markoviana
#'
#' @param transitionMatrix 
#' @param name 
#' @param states 
#'
#' @return
#' @export
#'
#' @examples
as.MarkovChain <- function(transitionMatrix, states){
  
  # Markov chain
  p_load(markovchain)
  
  Msg("states: ", yellow(states))
  
  # Matriz markoviana
  markovChain <- new(
    Class = "markovchain",
    transitionMatrix = transitionMatrix,
    name = "MarkovChain", 
    states = as.character(states)
  )
  
  # Retorno da funcao
  return(markovChain)
}
####
## Fim
#
