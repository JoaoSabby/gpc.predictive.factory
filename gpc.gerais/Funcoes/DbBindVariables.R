#' @title Referência a variável do bloco PL/SQL em consultas dbplyr
#'
#' @usage
#' DbBindVariables(bindVariable)
#'
#' @description
#' Insere, numa consulta dbplyr, a referência a uma variável declarada no bloco PL/SQL do
#' CTAS por `DbDeclareBindVariable()`. O SQL renderizado fica idêntico entre execuções, e
#' o valor entra somente na declaração da variável.
#'
#' @details
#' O template do CTAS guarda o comando em um literal `q'[ ... ]'`. A expressão devolvida
#' fecha esse literal, concatena a variável e abre um novo literal:
#' `]' || "variavel" || q'[`. Como a variável contém o texto do literal SQL já tipado
#' (por exemplo, `DATE '2026-06-01'` ou `6`), a expressão não acrescenta apóstrofos.
#'
#' @param bindVariable Caractere com o nome da variável declarada no bloco PL/SQL.
#'
#' @returns Objeto `sql` do dbplyr com a expressão de concatenação.
#'
#' @seealso \code{\link{DbDeclareBindVariable}}, \code{\link{DbCreateTableMemoryFromQuery}}
#'
#' @references
#' Oracle. PL/SQL Language Reference 19c: Literals (q-quoted strings).
#' https://docs.oracle.com/en/database/oracle/oracle-database/19/lnpls/plsql-language-fundamentals.html
#'
#' @importFrom dbplyr sql
#'
#' @export
DbBindVariables <- function(bindVariable) {
  # Fecha o literal q'[...]', concatena a variavel PL/SQL e reabre o literal
  sql(paste0("]' || \"", bindVariable, "\" || q'["))
}
####
## Fim
#
