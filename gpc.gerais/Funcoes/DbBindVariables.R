#' @title Bind variable do Oracle em consultas dbplyr
#'
#' @usage
#' DbBindVariables(bindVariable)
#'
#' @description
#' Insere, numa consulta dbplyr, o placeholder `:bindVariable` de uma bind variable do
#' Oracle. O valor fica fora do texto SQL: `DbCreateTableMemoryFromQuery()` declara a
#' variável no bloco PL/SQL (`DbDeclareBindVariable()`) e a associa ao placeholder por
#' `DBMS_SQL.BIND_VARIABLE` no `INSERT` que carrega a tabela.
#'
#' @details
#' O texto SQL enviado ao Oracle é o mesmo em qualquer data de referência, e o valor
#' chega ao otimizador como bind variable (visível em `V$SQL_BIND_CAPTURE`). Onde o
#' Oracle não aceita bind variable, como no `CREATE TABLE ... AS SELECT` que define a
#' estrutura vazia da tabela (ORA-01027), `DbRenderBindVariables()` troca o
#' placeholder pelo literal do valor.
#'
#' @param bindVariable Caractere com o nome da variável, igual ao nome da coluna em
#'   `bindVariables` de `DbCreateTableMemoryFromQuery()`.
#'
#' @returns Objeto `sql` do dbplyr com o placeholder `:bindVariable`.
#'
#' @seealso \code{\link{DbDeclareBindVariable}}, \code{\link{DbRenderBindVariables}},
#'   \code{\link{DbCreateTableMemoryFromQuery}}
#'
#' @references
#' Oracle. PL/SQL Packages and Types Reference 19c: DBMS_SQL.
#' https://docs.oracle.com/en/database/oracle/oracle-database/19/arpls/DBMS_SQL.html
#'
#' @importFrom dbplyr sql
#'
#' @export
DbBindVariables <- function(bindVariable) {

  # Placeholder da bind variable, associado ao valor por DBMS_SQL.BIND_VARIABLE
  placeholder <- sql(paste0(":", bindVariable))

  # Retorna o placeholder
  return(placeholder)
}
####
## Fim
#
