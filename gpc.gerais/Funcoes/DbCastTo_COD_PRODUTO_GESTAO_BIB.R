#' Wrapper especifico para tipagem padrao de COD_PRODUTO_GESTAO_BIB
#'
#' @param expressaoAlvo Nome da coluna ou valor (opcional)
#'
#' @return Metadados em lista (para DbCast) ou instrucao sql (para mutate)
#'
#' @examples
#' \dontrun{
#' # Uso em lote omitindo o nome da coluna para tipar a chave primaria
#' DbCast(
#'   ProdutoBib = DbCastTo_COD_PRODUTO_GESTAO_BIB()
#' )
#' 
#' # Uso inline padronizando chaves estrangeiras durante a criacao
#' mutate(
#'   ProdutoBib = !!DbCastTo_COD_PRODUTO_GESTAO_BIB(COD_PRODUTO_GESTAO_BIB)
#' )
#' }
DbCastTo_COD_PRODUTO_GESTAO_BIB <- function(expressaoAlvo = NULL){
  
  # Captura a expressao exatamente como foi digitada na tela
  capturaAlvo <- substitute(expressaoAlvo)
  
  # Injeta a expressao capturada dinamicamente na funcao Integer ja construida
  resultado <- eval(
    bquote(
      DbCastToInteger(
        expressaoAlvo = .(capturaAlvo), 
        tamanho = 7
      )
    )
  )
  
  # Retorno da funcao
  return(resultado)
}
####
## Fim
#