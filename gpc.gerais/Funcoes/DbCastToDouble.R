#' Wrapper para tipagem de numeros decimais no banco
#'
#' @param expressaoAlvo Nome da coluna ou valor (opcional)
#' @param tamanho Quantidade de digitos totais
#' @param decimais Quantidade de casas decimais
#'
#' @return Metadados em lista (para DbCast) ou instrucao sql (para mutate)
#'
#' @examples
#' \dontrun{
#' # Uso em lote para variaveis monetarias
#' DbCast(
#'   ValorTotal = DbCastToDouble(15, 2)
#' )
#' 
#' # Uso inline forcando divisao exata
#' mutate(
#'   Taxa = !!DbCastToDouble(Taxa, 10, 4)
#' )
#' }
DbCastToDouble <- function(expressaoAlvo = NULL, tamanho = NULL, decimais = NULL){
  
  # Captura a expressao digitada antes do R tentar avaliar e gerar erro
  capturaAlvo <- substitute(expressaoAlvo)
  
  # Desloca as variaveis numericas caso a coluna tenha sido omitida na chamada
  if(is.null(decimais) && is.numeric(capturaAlvo)){
    
    decimais <- tamanho
    tamanho <- capturaAlvo
    expressaoAlvo <- NULL
    
    # Aplica aspas do banco de dados caso o usuario tenha passado o nome da coluna limpo
  } else if(is.name(capturaAlvo)){
    
    # Ajusta expressao alvo
    expressaoAlvo <- str_c('"', as.character(capturaAlvo), '"')
  }
  
  # Repassa os parametros devidamente ajustados para o motor central
  resultado <- DbCastSQL(
    tipo = "double", 
    expressaoAlvo = expressaoAlvo, 
    tamanho = tamanho, 
    decimais = decimais
  )
  
  # Retorno da funcao
  return(resultado)
}
####
## Fim
#