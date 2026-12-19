#' Wrapper para tipagem de textos e categorias
#'
#' @param expressaoAlvo Nome da coluna ou valor (opcional)
#' @param tamanho Quantidade maxima de caracteres
#'
#' @return Metadados em lista (para DbCast) ou instrucao sql (para mutate)
#'
#' @examples
#' \dontrun{
#' # Uso em lote para limitar o tamanho da string fisica
#' DbCast(
#'   CategoriaCliente = DbCastToCharacter(50)
#' )
#' 
#' # Uso inline injetando uma string literal padronizada
#' mutate(
#'   Status = !!DbCastToCharacter(Status, 10)
#' )
#' }
DbCastToCharacter <- function(expressaoAlvo = NULL, tamanho = NULL){
  
  # Captura a expressao digitada antes do R tentar avaliar e gerar erro
  capturaAlvo <- substitute(expressaoAlvo)
  
  # Verifica se o primeiro parametro e numerico indicando que o usuario omitiu o nome da coluna
  if(is.null(tamanho) && is.numeric(capturaAlvo)){
    
    tamanho <- capturaAlvo
    expressaoAlvo <- NULL
    
    # Aplica aspas do banco de dados caso o usuario tenha passado o nome da coluna limpo
  } else if(is.name(capturaAlvo)){
    
    # Ajusta expressao alvo
    expressaoAlvo <- str_c('"', as.character(capturaAlvo), '"')
  }
  
  # Repassa os parametros devidamente ajustados para o motor central
  resultado <- DbCastSQL(
    tipo = "character", 
    expressaoAlvo = expressaoAlvo, 
    tamanho = tamanho
  )
  
  # Retorno da funcao
  return(resultado)
}
####
## Fim
#