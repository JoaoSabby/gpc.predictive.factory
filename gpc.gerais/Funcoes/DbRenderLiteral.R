#' @title Converter um Valor do R no Literal SQL do Oracle
#'
#' @usage
#' DbRenderLiteral(valor)
#'
#' @description
#' Devolve o texto do literal SQL do Oracle equivalente a um valor escalar do R. É
#' usado na inicialização das variáveis do bloco PL/SQL (`DbDeclareBindVariable()`)
#' e na troca dos placeholders pelos valores onde a bind variable não é aceita
#' (`DbRenderBindVariables()`).
#'
#' @details
#' A conversão segue o tipo no R:
#'
#' | Valor no R | Literal SQL | Exemplo |
#' |---|---|---|
#' | `NA` | `NULL` | `NULL` |
#' | `POSIXct` ou `POSIXlt` | `TO_DATE` com hora, no fuso do objeto | `TO_DATE('2026-11-01 00:00:00', 'YYYY-MM-DD HH24:MI:SS')` |
#' | `Date` ou texto `AAAA-MM-DD` | `DATE` | `DATE '2026-11-01'` |
#' | número | `as.character()` (aceito pelo Oracle também em notação científica) | `36` |
#' | texto | entre apóstrofos, com apóstrofos internos duplicados | `'OF_INFLOW'` |
#'
#' As datas são sempre do tipo `DATE`, o tipo das colunas de data do projeto: um
#' literal `TIMESTAMP` obrigaria a conversão da coluna linha a linha e impediria o
#' partition pruning.
#'
#' @section Funções Chamadas:
#' ```{mermaid}
#' flowchart LR
#'   DbRenderLiteral --> stri_datetime_format
#'   DbRenderLiteral --> str_replace_all
#' ```
#'
#' @param valor Valor escalar: `Date`, `POSIXct`, número, texto ou `NA`. Quando o
#'   comprimento é maior que 1, apenas o primeiro elemento é considerado.
#'
#' @returns Vetor de caracteres de comprimento 1 com o literal SQL.
#'
#' @examples
#' \dontrun{
#' DbRenderLiteral(as.Date("2026-05-01"))
#' # "DATE '2026-05-01'"
#'
#' DbRenderLiteral(36L)
#' # "36"
#' }
#'
#' @seealso `DbDeclareBindVariable()`, `DbRenderBindVariables()`
#'
#' @references
#' Oracle. Database SQL Language Reference 19c: Literals.
#' \url{https://docs.oracle.com/en/database/oracle/oracle-database/19/sqlrf/Literals.html}
#'
#' @importFrom stringi stri_datetime_format
#' @importFrom stringr str_c str_replace_all fixed
#'
#' @export
DbRenderLiteral <- function(valor){

  ## Valor escalar
  # Considera apenas o primeiro elemento, preservando a classe do valor
  valor <- valor[1L]

  ## Valor ausente
  # Valor ausente resulta em NULL
  if(is.na(valor)){
    literalSql <- "NULL"
    return(literalSql)
  }

  ## Data com hora
  # TO_DATE preserva a hora no fuso do proprio objeto e mantem o tipo DATE da coluna
  if(inherits(valor, "POSIXt")){
    fusoValor <- attr(as.POSIXct(valor), "tzone")[1L]
    if(is.null(fusoValor) || is.na(fusoValor) || fusoValor == ""){
      fusoValor <- NULL
    }
    literalSql <- stringr::str_c(
      "TO_DATE('",
      stringi::stri_datetime_format(as.POSIXct(valor), "yyyy-MM-dd HH:mm:ss", tz = fusoValor),
      "', 'YYYY-MM-DD HH24:MI:SS')"
    )
    return(literalSql)
  }

  ## Data sem hora
  # Date ou texto no formato AAAA-MM-DD
  isDataTexto <- is.character(valor) && grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", valor)
  if(inherits(valor, "Date") || isDataTexto){
    literalSql <- stringr::str_c("DATE '", as.character(as.Date(valor)), "'")
    return(literalSql)
  }

  ## Numero
  # as.character usa ponto decimal e, em valores extremos, notacao cientifica aceita pelo Oracle
  if(is.numeric(valor)){
    literalSql <- as.character(valor)
    return(literalSql)
  }

  ## Texto
  # Texto entre apostrofos, com os apostrofos internos duplicados
  literalSql <- stringr::str_c(
    "'", stringr::str_replace_all(as.character(valor), stringr::fixed("'"), "''"), "'"
  )

  # Retorna o literal SQL
  return(literalSql)
}
####
## Fim
#
