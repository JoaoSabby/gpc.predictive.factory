#' @title Declarar uma Variável do Bloco PL/SQL com o Literal SQL do seu Valor
#'
#' @usage
#' DbDeclareBindVariable(nomeVariavel, valor)
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Monta a linha de declaração de uma variável do bloco PL/SQL do template de
#' CTAS (`ctas_create_table_inmemory_as_select.sql.template`). O valor da
#' variável é o texto do literal SQL equivalente ao valor do R, pronto para ser
#' concatenado na query por `DbBindVariables()`.
#'
#' @details
#' A função `DbBindVariables()` insere na query o trecho
#' `]' || "nomeVariavel" || q'[`, que concatena o conteúdo da variável PL/SQL
#' no texto do comando antes do `EXECUTE IMMEDIATE`. Como a concatenação insere
#' o conteúdo sem delimitadores, a variável precisa conter o literal SQL
#' completo, com apóstrofos e tipo, e não apenas o valor. Sem isso, uma data como
#' `2023-06-01` seria lida pelo Oracle como a subtração \eqn{2023 - 6 - 1}.
#'
#' A conversão do valor segue o tipo no R:
#'
#' | Valor no R | Literal SQL | Exemplo |
#' |---|---|---|
#' | `NA` | `NULL` | `NULL` |
#' | `POSIXct` ou `POSIXlt` | `TO_DATE` com hora | `TO_DATE('2026-11-01 00:00:00', 'YYYY-MM-DD HH24:MI:SS')` |
#' | `Date` ou texto `AAAA-MM-DD` | `DATE` | `DATE '2026-11-01'` |
#' | número | texto sem notação científica | `36` |
#' | texto | entre apóstrofos, com apóstrofos internos duplicados | `'OF_INFLOW'` |
#'
#' O literal resultante é envolvido em apóstrofos de PL/SQL, com os apóstrofos
#' internos duplicados, e a linha de declaração assume a forma:
#'
#' ```sql
#' "dataFeature" VARCHAR2(4000) := 'DATE ''2026-05-01''';
#' ```
#'
#' ::: {.callout-note}
#' **Datas sempre como `DATE`:** as colunas de data do projeto, como
#' `DATA_REFERENCIA`, são do tipo `DATE`. Um literal `TIMESTAMP` obrigaria o
#' Oracle a converter a coluna linha a linha e impediria o partition pruning.
#' Por esse motivo, o `POSIXct` é convertido por `TO_DATE` com hora, formatado no
#' fuso do próprio objeto (atributo `tzone`), o que preserva a hora lida do banco.
#' :::
#'
#' ::: {.callout-warning}
#' **Uso nas lineages:** como a variável já contém um literal `DATE`, a chamada
#' `DbBindVariables()` não deve ser envolvida por `TO_DATE()` na query.
#' :::
#'
#' @section Funções Chamadas:
#' ```{mermaid}
#' flowchart LR
#'   DbDeclareBindVariable --> str_c
#'   DbDeclareBindVariable --> format
#'   DbDeclareBindVariable --> gsub
#' ```
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(DbDeclareBindVariable, code = FALSE),
#'   "DbDeclareBindVariable_fluxo")`
#'
#' @param nomeVariavel Vetor de caracteres de comprimento 1 com o nome da
#'   variável, igual ao nome usado em `DbBindVariables()` na query. O nome é
#'   declarado entre aspas duplas, o que preserva maiúsculas e minúsculas.
#' @param valor Valor escalar da variável: `Date`, `POSIXct`, número, texto ou
#'   `NA`. Quando o comprimento é maior que 1, apenas o primeiro elemento é
#'   considerado, com a classe preservada.
#'
#' @returns Vetor de caracteres de comprimento 1 com a linha de declaração da
#'   variável no formato `"nome" VARCHAR2(4000) := '<literal SQL>';`.
#'
#' @examples
#' \dontrun{
#' DbDeclareBindVariable("dataFeature", as.Date("2026-05-01"))
#' # "\"dataFeature\" VARCHAR2(4000) := 'DATE ''2026-05-01''';"
#'
#' DbDeclareBindVariable("janelaHistorico", 36L)
#' # "\"janelaHistorico\" VARCHAR2(4000) := '36';"
#'
#' # Declaracao de todas as variaveis de uma tibble, uma linha por coluna
#' bindVariablesDeclare <- stringr::str_c(
#'   mapply(
#'     FUN = DbDeclareBindVariable,
#'     nomeVariavel = names(bindVariables),
#'     valor = lapply(bindVariables, `[`, 1L),
#'     USE.NAMES = FALSE
#'   ),
#'   collapse = "\n"
#' )
#' }
#'
#' @seealso `DbBindVariables()`, `DbCreateTableMemoryFromQuery()`,
#'   `TemplateRender()`
#'
#' @references
#' Oracle. Database SQL Language Reference 19c: Literals.
#' \url{https://docs.oracle.com/en/database/oracle/oracle-database/19/sqlrf/Literals.html}
#'
#' Oracle. Database PL/SQL Language Reference 19c: Declarations.
#' \url{https://docs.oracle.com/en/database/oracle/oracle-database/19/lnpls/plsql-language-fundamentals.html}
#'
#' Oracle. Database VLDB and Partitioning Guide 19c: Partition Pruning.
#' \url{https://docs.oracle.com/en/database/oracle/oracle-database/19/vldbg/partition-pruning.html}
#'
#' @importFrom stringr str_c
#'
#' @export
DbDeclareBindVariable <- function(nomeVariavel, valor){

  # Considera apenas o primeiro elemento, preservando a classe do valor
  valor <- valor[1L]

  # Conversao do valor no texto do literal SQL, conforme o tipo no R
  # Valor ausente resulta em NULL
  if(is.na(valor)){
    literalSql <- "NULL"

  # Data com hora: TO_DATE preserva a hora e mantem o tipo DATE da coluna
  } else if(inherits(valor, "POSIXt")){
    literalSql <- stringr::str_c(
      "TO_DATE('", format(valor, "%Y-%m-%d %H:%M:%S"),
      "', 'YYYY-MM-DD HH24:MI:SS')"
    )

  # Data sem hora, como Date ou como texto no formato AAAA-MM-DD
  } else if(inherits(valor, "Date") ||
            (is.character(valor) && grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", valor))){
    literalSql <- stringr::str_c("DATE '", format(as.Date(valor), "%Y-%m-%d"), "'")

  # Numero sem notacao cientifica, independente das configuracoes regionais
  } else if(is.numeric(valor)){
    literalSql <- format(valor, scientific = FALSE, trim = TRUE, digits = 15)

  # Texto entre apostrofos, com os apostrofos internos duplicados
  } else {
    literalSql <- stringr::str_c(
      "'", gsub("'", "''", as.character(valor), fixed = TRUE), "'"
    )
  }

  # Linha de declaracao da variavel PL/SQL
  # O literal e envolvido em apostrofos de PL/SQL, com os apostrofos internos
  # duplicados, para que o conteudo da variavel seja o proprio texto do literal.
  # O nome entre aspas duplas preserva maiusculas e minusculas.
  declaracao <- stringr::str_c(
    '"', nomeVariavel, '" VARCHAR2(4000) := ',
    "'", gsub("'", "''", literalSql, fixed = TRUE), "';"
  )

  # Retorna a linha de declaracao
  return(declaracao)
}
####
## Fim
#
