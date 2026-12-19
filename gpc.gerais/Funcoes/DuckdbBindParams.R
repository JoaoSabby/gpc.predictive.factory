#' @title Substituir os Parâmetros de um Comando DuckDB por Literais SQL
#'
#' @usage
#' DuckdbBindParams(statement, params, conn = DuckdbConnection())
#'
#' @description
#' Devolve o comando SQL com cada marcador `?` trocado pelo literal SQL do valor
#' correspondente em `params`, na ordem em que os marcadores aparecem. É usada nos comandos
#' que leem ou gravam os catálogos servidos pelo Quack (`im` e `dk`), que não aceitam
#' parâmetros de prepared statement.
#'
#' @details
#' No DuckDB 2.0.1, um comando com `?` que referencia um catálogo anexado pelo Quack falha
#' já no prepare, com a mensagem `Values were not provided for the following parameters`:
#' o cliente envia o texto do comando ao servidor sem os valores. Os mesmos comandos, com
#' os valores escritos como literais, executam normalmente.
#'
#' Os literais são produzidos por `DBI::dbQuoteLiteral()` na conexão do DuckDB, que trata
#' texto (com apóstrofos duplicados), números, datas (`'AAAA-MM-DD'::date`), valores
#' lógicos, `NA` (como `NULL`) e `blob`. Cada elemento de `params` pode ter comprimento 1
#' ou `n`; quando algum tem comprimento `n > 1`, a função devolve `n` comandos, um por
#' linha, com os elementos de comprimento 1 repetidos.
#'
#' ::: {.callout-note}
#' **Marcadores:** todo `?` do texto é tratado como marcador. O comando não deve conter
#' `?` dentro de literais de texto. Conteúdos binários grandes, como modelos e relatórios,
#' devem ser gravados por tabela registrada (`duckdb::duckdb_register()`), e não como
#' literal.
#' :::
#'
#' @param statement Caractere de comprimento 1 com o comando SQL e os marcadores `?`.
#' @param params Lista com um elemento por marcador, na ordem dos marcadores.
#' @param conn Conexão DBI com o DuckDB usada na conversão dos literais (padrão:
#'   `DuckdbConnection()`).
#'
#' @returns Vetor de caracteres com um comando por linha de parâmetros (comprimento 1
#'   quando todos os elementos de `params` têm comprimento 1).
#'
#' @seealso \code{\link{DuckdbConnection}}, \code{\link[DBI]{dbQuoteLiteral}}
#'
#' @references
#' DuckDB. Quack Remote Protocol.
#' https://duckdb.org/docs/current/quack/overview
#'
#' DuckDB. Prepared Statements.
#' https://duckdb.org/docs/current/sql/query_syntax/prepared_statements
#'
#' R Special Interest Group on Databases (R-SIG-DB), Wickham H., Müller K. DBI: R Database
#' Interface. https://dbi.r-dbi.org/
#'
#' @examples
#' \dontrun{
#' DBI::dbGetQuery(
#'   conn = DuckdbConnection(),
#'   statement = DuckdbBindParams(
#'     "SELECT * FROM im.ML_LIBRARY_OPTION WHERE OPTION_KEY = ?",
#'     list("predy_engine_model")
#'   )
#' )
#' }
#'
#' @importFrom DBI dbQuoteLiteral
#'
#' @export
DuckdbBindParams <- function(statement, params, conn = DuckdbConnection()){

  ## Validacao dos argumentos
  # Comando unico e lista de parametros
  if(!is.character(statement) || length(statement) != 1L){
    stop("statement deve ser um texto de comprimento 1.", call. = FALSE)
  }
  if(!is.list(params)){
    stop("params deve ser uma lista.", call. = FALSE)
  }

  # Partes do comando entre os marcadores
  partes <- strsplit(paste0(statement, " "), "?", fixed = TRUE)[[1L]]
  if(length(partes) - 1L != length(params)){
    stop(
      "O comando tem ", length(partes) - 1L, " marcadores e params tem ",
      length(params), " valores.", call. = FALSE
    )
  }

  # Sem marcadores, o comando segue como esta
  if(length(params) == 0L){
    return(statement)
  }

  ## Linhas de parametros
  # Comprimento comum: elementos de comprimento 1 sao repetidos
  comprimentos <- lengths(params)
  nLinhas <- max(comprimentos)
  if(any(!comprimentos %in% c(1L, nLinhas))){
    stop("Os elementos de params devem ter comprimento 1 ou ", nLinhas, ".", call. = FALSE)
  }

  ## Montagem dos comandos
  # Literal SQL de cada valor, por linha, intercalado com as partes do comando
  comandos <- vapply(
    X = seq_len(nLinhas),
    FUN = \(linha){
      literais <- vapply(
        X = params,
        FUN = \(valor) as.character(DBI::dbQuoteLiteral(conn, valor[min(linha, length(valor))])),
        FUN.VALUE = character(1L)
      )
      paste0(c(rbind(partes[-length(partes)], literais), partes[length(partes)]), collapse = "")
    },
    FUN.VALUE = character(1L)
  )

  # Retorna os comandos sem o espaco final acrescentado na divisao
  return(sub(" $", "", comandos))
}
####
## Fim
#
