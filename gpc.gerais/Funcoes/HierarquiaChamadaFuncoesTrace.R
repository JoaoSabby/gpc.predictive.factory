#' Hirarquia de chamada de funcoes do trace
#'
#' @return
#' @export
#'
#' @examples
HierarquiaChamadaFuncoesTrace <- function(){
  
  # Carrega dados de trace
  dadosTrace <- CarregarTrace()
  
  # Inicializa identacao
  identacao <- -1L
  
  resultado <- tibble(
    Linha = character()
  )
  
  # Exibe hierarquia
  for(linha in 1:nrow(dadosTrace)){
    
    if(dadosTrace$Trace[linha] == "Entrou"){
      
      identacao <- identacao + 1L
      
      resultado %<>% 
        bind_rows(
          tibble(
            Linha = str_c(
              str_c(
                rep(
                  x = " ",
                  times = identacao
                ),
                collapse = ""
              ),  
              dadosTrace$Script[linha]
            )
          )
        )
      
    } else {
      identacao <- identacao - 1L
    }
  }
  
  # Retorna trace
  return(resultado)
}
####
## Fim
#