#' Wrapper para tipagem booleana segura (NUMBER(1))
#'
#' @param expressaoAlvo Nome da coluna ou valor (opcional)
#'
#' @return Metadados em lista (para DbCast) ou instrucao sql (para mutate)
#'
#' @examples
#' \dontrun{
#' # Uso em lote indicando que a coluna sera NUMBER(1)
#' DbCast(
#'   Ativo = DbCastToLogical()
#' )
#' 
#' # Uso inline inserindo uma flag constante otimizada
#' mutate(
#'   Ativo = !!DbCastToLogical(Ativo),
#'   Incidencia = !!DbCastToLogical(1),
#'   Flag = !!DbCastToLogical(TRUE)
#' )
#' }
DbCastToLogical <- function(expressaoAlvo = NULL){
  
  # Captura a expressao digitada antes do R tentar avaliar e gerar erro
  capturaAlvo <- substitute(expressaoAlvo)
  
  # Avalia se a entrada e um valor logico nativo do R (TRUE ou FALSE)
  if (is.logical(capturaAlvo)){
    
    # Traduz o valor booleano para a representacao oracular em texto usando conversao inteira
    expressaoAlvo <- as.character(as.integer(capturaAlvo))
    
    # Aplica aspas do banco de dados caso o usuario tenha passado o nome da coluna limpo
  } else if (is.name(capturaAlvo)){
    
    expressaoAlvo <- str_c('"', as.character(capturaAlvo), '"')
  }
  
  # Repassa os parametros devidamente ajustados para o motor central
  resultado <- DbCastSQL(
    tipo = "logical", 
    expressaoAlvo = expressaoAlvo
  )
   
  # Retorno da funcao
  return(resultado)
}
####
## Fim
#