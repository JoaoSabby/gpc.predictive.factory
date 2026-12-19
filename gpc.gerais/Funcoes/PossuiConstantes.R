#' Indica se os dados possuem colunas sem variabilidade
#'
#' @param dados 
#'
#' @return
#' @export
#'
#' @examples
PossuiConstantes <- function(dados, exibirConstantes = FALSE){
  
  # Colunas existes
  colunasAtual <- dados |> 
    colnames()
  
  # Colunas existes sem constantes
  colunasEliminandoConstantes <- dados |> 
    EliminarConstantes() |> 
    colnames()
  
  # Busca colunas eliminadas
  variaveisConstante <- setdiff(
    x = colunasAtual,
    y = colunasEliminandoConstantes
  )
  
  # Se exibe constantes
  if(exibirConstantes){
    # Se possui constantes
    if(length(variaveisConstante) > 0){
      # Exibe as constantes
      Msg("Variaveis com conteudo constante  identificadas: ", str_c(variaveisConstante, collapse = ", "))
    }
  }
  
  # Se possui constantes
  if(length(variaveisConstante) > 0){
    possuiConstantes <- TRUE
  } else {
    possuiConstantes <- FALSE
  }
  
  # Retorno da funcao
  return(possuiConstantes) 
}
####
## Fim
#
