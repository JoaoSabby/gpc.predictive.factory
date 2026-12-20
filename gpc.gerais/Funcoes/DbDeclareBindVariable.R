#' @title Declarar uma Variável Tipada do Bloco PL/SQL
#'
#' @usage
#' DbDeclareBindVariable(nomeVariavel, valor)
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Monta a linha de declaração de uma variável do bloco PL/SQL do template
#' `oracle_create_table_inmemory_from_query.sql.template`, com o tipo Oracle do valor
#' do R e inicializada com o seu literal (`DbRenderLiteral()`). A variável é associada
#' ao placeholder `:nomeVariavel` da query (`DbBindVariables()`) pela cláusula `USING`
#' do `EXECUTE IMMEDIATE`.
#'
#' @details
#' O tipo segue a classe do valor no R:
#'
#' | Valor no R | Tipo PL/SQL |
#' |---|---|
#' | `Date`, `POSIXct`, `POSIXlt` ou texto `AAAA-MM-DD` | `DATE` |
#' | número | `NUMBER` |
#' | demais | `VARCHAR2(4000)` |
#'
#' A linha de declaração assume a forma:
#'
#' ```sql
#' "dataFeature" DATE := DATE '2026-05-01';
#' ```
#'
#' O nome entre aspas duplas preserva maiúsculas e minúsculas. O nome precisa ser um
#' identificador simples (letra seguida de letras, dígitos ou `_`), pois também compõe
#' o placeholder da query.
#'
#' @section Funções Chamadas:
#' ```{mermaid}
#' flowchart LR
#'   DbDeclareBindVariable --> DbRenderLiteral
#'   DbDeclareBindVariable --> str_c
#' ```
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(DbDeclareBindVariable, code = FALSE),
#'   "DbDeclareBindVariable_fluxo")`
#'
#' @param nomeVariavel Vetor de caracteres de comprimento 1 com o nome da
#'   variável, igual ao nome usado em `DbBindVariables()` na query.
#' @param valor Valor escalar da variável: `Date`, `POSIXct`, número, texto ou
#'   `NA`. Quando o comprimento é maior que 1, apenas o primeiro elemento é
#'   considerado, com a classe preservada.
#'
#' @returns Vetor de caracteres de comprimento 1 com a linha de declaração da
#'   variável no formato `"nome" <TIPO> := <literal SQL>;`.
#'
#' @examples
#' \dontrun{
#' DbDeclareBindVariable("dataFeature", as.Date("2026-05-01"))
#' # "\"dataFeature\" DATE := DATE '2026-05-01';"
#'
#' DbDeclareBindVariable("janelaHistorico", 36L)
#' # "\"janelaHistorico\" NUMBER := 36;"
#' }
#'
#' @seealso `DbBindVariables()`, `DbRenderLiteral()`, `DbCreateTableMemoryFromQuery()`
#'
#' @references
#' Oracle. Database PL/SQL Language Reference 19c: Declarations.
#' \url{https://docs.oracle.com/en/database/oracle/oracle-database/19/lnpls/plsql-language-fundamentals.html}
#'
#' @importFrom cli cli_abort
#' @importFrom stringr str_c
#'
#' @export
DbDeclareBindVariable <- function(nomeVariavel, valor){

  ## Validacao do nome
  # O nome compoe o placeholder da query e precisa ser um identificador simples
  if(!grepl("^[A-Za-z][A-Za-z0-9_]*$", nomeVariavel)){
    cli::cli_abort("O nome da bind variable \"{nomeVariavel}\" não é um identificador válido.")
  }

  ## Valor escalar
  # Considera apenas o primeiro elemento, preservando a classe do valor
  valor <- valor[1L]

  ## Tipo PL/SQL
  # Texto e o tipo padrao
  tipoVariavel <- "VARCHAR2(4000)"

  # Numero
  if(is.numeric(valor)){
    tipoVariavel <- "NUMBER"
  }

  # Data, com ou sem hora, ou texto no formato AAAA-MM-DD
  isDataTexto <- is.character(valor) && grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", valor)
  if(inherits(valor, c("Date", "POSIXt")) || isDataTexto){
    tipoVariavel <- "DATE"
  }

  ## Declaracao
  # Linha de declaracao, inicializada com o literal do valor
  declaracao <- stringr::str_c(
    '"', nomeVariavel, '" ', tipoVariavel, " := ", DbRenderLiteral(valor), ";"
  )

  # Retorna a linha de declaracao
  return(declaracao)
}
####
## Fim
#
