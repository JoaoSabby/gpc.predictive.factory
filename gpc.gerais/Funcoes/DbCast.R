#' @title Converter os Tipos de Várias Colunas de uma Consulta Oracle
#'
#' @usage
#' DbCast(.data, ...)
#'
#' @description
#' Aplica, em um único `mutate()`, as conversões de tipo SQL definidas por pares
#' `coluna = DbCastTo*()` a uma consulta \pkg{dbplyr} no Oracle.
#'
#' @details
#' Cada função `DbCastTo*()` chamada sem expressão retorna os metadados do tipo
#' (\code{\link{DbCastSQL}}). Para cada coluna, o nome recebe aspas duplas e é
#' combinado com esses metadados para gerar a instrução `CAST`, injetada no
#' `mutate()` com `!!!`.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(DbCast, code = FALSE),
#'   "DbCast_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(DbCast, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "DbCast_dependencias")`
#'
#' @param .data Consulta \pkg{dbplyr} (`tbl_lazy`) no Oracle.
#' @param ... Pares nomeados `coluna = DbCastTo*()`.
#'
#' @returns Consulta \pkg{dbplyr} com as colunas convertidas.
#'
#' @seealso \code{\link{DbCastSQL}}, \code{\link{DbCastToInteger}},
#'   \code{\link{DbCastToDate}}, \code{\link{DbCastTo_SEQUENCIA_CLIENTE}}
#'
#' @references
#' Oracle Database SQL Language Reference 19c: CAST.
#' \url{https://docs.oracle.com/en/database/oracle/oracle-database/19/sqlrf/CAST.html}
#'
#' @examples
#' \dontrun{
#' # Uso inline com o operador !!
#' consulta <- Db("CLIENTE") |>
#'   mutate(Ativo = !!DbCastToLogical(Ativo))
#'
#' # Uso em lote, sem o operador !!
#' consultaFinal <- consulta |>
#'   DbCast(
#'     Cli = DbCastTo_SEQUENCIA_CLIENTE(),
#'     DATA_REFERENCIA = DbCastToDate()
#'   )
#' }
#'
#' @importFrom dplyr mutate
#' @importFrom stats setNames
#' @importFrom stringr str_c
#' @export
DbCast <- function(.data, ...){
  
  # Converte os argumentos dinamicos fornecidos em uma lista chamada regras
  regras <- list(...)
  
  # Gera a conversao SQL de cada coluna: o nome recebe aspas duplas (padrao Oracle)
  # e o motor central DbCastSQL reutiliza os metadados da regra
  querySQL <- lapply(
    X = stats::setNames(names(regras), names(regras)),
    FUN = function(coluna){
      DbCastSQL(
        tipo = regras[[coluna]]$tipo,
        expressaoAlvo = str_c('"', coluna, '"'),
        tamanho = regras[[coluna]]$tamanho,
        decimais = regras[[coluna]]$decimais
      )
    }
  )
  
  # Aplica as instrucoes contidas na lista querySQL como um mutate na base original
  queryModificada <- .data |> 
    mutate(
      !!!querySQL
    )
  
  # Retorno da base com as colunas perfeitamente tipadas
  return(queryModificada)
}
####
## Fim
#
