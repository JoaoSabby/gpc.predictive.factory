#' @title Converter para Inteiro no Oracle
#'
#' @usage
#' DbCastToInteger(expressaoAlvo = NULL, tamanho = NULL)
#'
#' @description
#' Gera a conversão `CAST(x AS NUMBER(tamanho, 0))` para uma coluna ou expressão, ou os
#' metadados do tipo para \code{\link{DbCast}}.
#'
#' @details
#' A expressão é capturada sem avaliação (`substitute()`): um nome simples de coluna
#' recebe aspas duplas. Quando o primeiro argumento é numérico e `tamanho` é omitido,
#' ele é interpretado como `tamanho` (ex.: `DbCastToInteger(9)`), e a função retorna os
#' metadados.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(DbCastToInteger, code = FALSE),
#'   "DbCastToInteger_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(DbCastToInteger, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "DbCastToInteger_dependencias")`
#'
#' @param expressaoAlvo Nome da coluna, expressão ou `NULL`.
#' @param tamanho Inteiro com a quantidade de dígitos.
#'
#' @returns Objeto `sql` com a conversão ou lista de metadados (ver
#'   \code{\link{DbCastSQL}}).
#'
#' @seealso \code{\link{DbCastSQL}}, \code{\link{DbCast}}
#'
#' @references
#' Oracle Database SQL Language Reference 19c: CAST.
#' \url{https://docs.oracle.com/en/database/oracle/oracle-database/19/sqlrf/CAST.html}
#'
#' @examples
#' \dontrun{
#' DbCast(consulta, Cli = DbCastToInteger(9))
#' mutate(consulta, rn = !!DbCastToInteger(Cli, 2))
#' }
#'
#' @importFrom stringr str_c
#' @export
DbCastToInteger <- function(expressaoAlvo = NULL, tamanho = NULL){
  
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
    tipo = "integer", 
    expressaoAlvo = expressaoAlvo, 
    tamanho = tamanho
  )
  
  # Retorno da funcao
  return(resultado)
}
####
## Fim
#
