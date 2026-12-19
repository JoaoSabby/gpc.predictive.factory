#' Gera lista com fracoes de um vetor
#'
#' @param vetor 
#' @param qtdFracoes 
#'
#' @return
#' @export
#'
#' @examples
FracionarVetor <- function(vetor, qtdFracoes = 5L){
  
  #### Valida parametros ####
  if(missing(vetor)){
    ErroParametroNaoInformado("vetor")
  }
  
  # Converte para inteiro
  qtdFracoes <- as.integer(qtdFracoes)

  #### Processamento ####
  
  # Tamanho do vetor
  tam <- length(vetor)
  
  if(is.na(tam)){
    print("tam <- length(vetor) contem NA no 'tam'")
  }
  
  # Se nao possui elementos para fracionar
  if(tam <= qtdFracoes){
    return(list(vetor))
  }
  
  # Fracoes do vetor
  fracoes <- list()
  
  # Quantidade de elementos de cada fracao
  qtdElemntosFracao <- ceiling(tam / qtdFracoes)
  
  # Inicializa posicao inicial do vetor
  iniFracao <- 1L
  
  # Inicializa posicao final do vetor
  fimFracao <- qtdElemntosFracao

  # Gera as fracoes do vetor
  for(i in 1:qtdFracoes){
    
    # Extrai fracao do vetor
    fracoes[[i]] <- vetor[iniFracao:fimFracao]
    
    # Calcula inicio da proxima fracao
    iniFracao <- fimFracao + 1L
    
    # Se finalizou o vetor
    if(iniFracao > tam){
      break()
    }
    
    # Calcula fim da proxima fracao
    fimFracao <- min(tam, fimFracao + qtdElemntosFracao)
  }

  # Retorno da funcao
  return(fracoes)
}
####
## Fim
#