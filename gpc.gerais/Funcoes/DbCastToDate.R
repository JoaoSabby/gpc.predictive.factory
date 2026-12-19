#' @title Converter para Data no Oracle
#'
#' @usage
#' DbCastToDate(expressaoAlvo = NULL)
#'
#' @description
#' Gera a conversão `CAST(x AS DATE)` para uma coluna ou expressão, ou os
#' metadados do tipo para \code{\link{DbCast}}.
#'
#' @details
#' A expressão é capturada sem avaliação (`substitute()`): um nome simples de coluna
#' recebe aspas duplas. Uma coluna `DATE` é mantida sem conversão para texto; um texto
#' `'AAAA-MM-DD'` é convertido pelo `NLS_DATE_FORMAT` da sessão (ver
#' \code{\link{DbCastSQL}}).
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(DbCastToDate, code = FALSE),
#'   "DbCastToDate_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(DbCastToDate, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "DbCastToDate_dependencias")`
#'
#' @param expressaoAlvo Nome da coluna, expressão ou `NULL`.
#'
#' @returns Objeto `sql` com a conversão ou lista de metadados (ver
#'   \code{\link{DbCastSQL}}).
#'
#' @seealso \code{\link{DbCastSQL}}, \code{\link{DbCast}}
#'
#' @references
#' Oracle Database SQL Language Reference 19c: TO_DATE.
#' \url{https://docs.oracle.com/en/database/oracle/oracle-database/19/sqlrf/TO_DATE.html}
#'
#' @examples
#' \dontrun{
#' DbCast(consulta, DATA_REFERENCIA = DbCastToDate())
#' mutate(consulta, Data = !!DbCastToDate(Data))
#' }
#'
#' @importFrom stringr str_c
#' @export
DbCastToDate <- function(expressaoAlvo = NULL){
  
  # Captura a expressao digitada antes do R tentar avaliar e gerar erro
  capturaAlvo <- substitute(expressaoAlvo)
  
  # Aplica aspas do banco de dados caso o usuario tenha passado o nome da coluna limpo
  if(is.name(capturaAlvo)){
    
    # Ajusta expressao alvo
    expressaoAlvo <- str_c('"', as.character(capturaAlvo), '"')
  }
  
  # Repassa os parametros devidamente ajustados para o motor central
  resultado <- DbCastSQL(
    tipo = "date", 
    expressaoAlvo = expressaoAlvo
  )
  
  # Retorno da funcao
  return(resultado)
}
####
## Fim
#
