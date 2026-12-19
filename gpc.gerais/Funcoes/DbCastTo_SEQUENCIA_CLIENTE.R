#' @title Converter para o Tipo Padrão de SEQUENCIA_CLIENTE
#'
#' @usage
#' DbCastTo_SEQUENCIA_CLIENTE(expressaoAlvo = NULL)
#'
#' @description
#' Atalho para `DbCastToInteger(expressaoAlvo, tamanho = 9)`, o tipo padrão da chave
#' de cliente (`NUMBER(9, 0)`).
#'
#' @details
#' A expressão é capturada sem avaliação e repassada a \code{\link{DbCastToInteger}}
#' com `bquote()`, preservando o nome da coluna.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(DbCastTo_SEQUENCIA_CLIENTE, code = FALSE),
#'   "DbCastTo_SEQUENCIA_CLIENTE_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(DbCastTo_SEQUENCIA_CLIENTE, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "DbCastTo_SEQUENCIA_CLIENTE_dependencias")`
#'
#' @param expressaoAlvo Nome da coluna, expressão ou `NULL`.
#'
#' @returns Objeto `sql` com a conversão ou lista de metadados (ver
#'   \code{\link{DbCastSQL}}).
#'
#' @seealso \code{\link{DbCastToInteger}}, \code{\link{DbCast}}
#'
#' @references
#' Oracle Database SQL Language Reference 19c: CAST.
#' \url{https://docs.oracle.com/en/database/oracle/oracle-database/19/sqlrf/CAST.html}
#'
#' @examples
#' \dontrun{
#' DbCast(consulta, Cli = DbCastTo_SEQUENCIA_CLIENTE())
#' mutate(consulta, Cli = !!DbCastTo_SEQUENCIA_CLIENTE(Cli))
#' }
#'
#' @export
DbCastTo_SEQUENCIA_CLIENTE <- function(expressaoAlvo = NULL){
  
  # Captura a expressao exatamente como foi digitada na tela
  capturaAlvo <- substitute(expressaoAlvo)
  
  # Injeta a expressao capturada dinamicamente na funcao Integer ja construida
  resultado <- eval(
    bquote(
      DbCastToInteger(
        expressaoAlvo = .(capturaAlvo), 
        tamanho = 9
      )
    )
  )
  
  # Retorno da funcao
  return(resultado)
}
####
## Fim
#
