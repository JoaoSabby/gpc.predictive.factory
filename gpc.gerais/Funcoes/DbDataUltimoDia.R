#' @title Conversão de Data para o Último Dia do Mês no Oracle
#'
#' @usage DbDataUltimoDia(data)
#'
#' @description
#' A função \code{DbDataUltimoDia} constrói uma instrução SQL interpretável por bancos
#' Oracle, encapsulada como objeto da classe \code{sql} do pacote \pkg{dbplyr}.
#' O objetivo é converter uma data no último dia correspondente ao seu mês de
#' referência, utilizando a função nativa \code{LAST_DAY()} do próprio Oracle.
#'
#' @details
#' Quando processada, a função matemática que descreve a transição temporal é:
#' \deqn{f(d) = \text{LAST\_DAY}(d)}
#'
#' @param data Expressão, texto ou nome de coluna referente à data de processamento.
#'
#' @return Um objeto da classe \code{sql} contendo a instrução em texto formatado.
#'
#' @seealso \code{\link[dbplyr]{sql}}, \code{\link[dplyr]{mutate}}
#'
#' @references
#' Oracle. (2023). \textit{Oracle Database SQL Language Reference}. Oracle Corporation.
#' Disponível em: 
#' \url{https://docs.oracle.com/en/database/oracle/oracle-database/19/sqlrf/LAST_DAY.html}
#'
#' @examples
#' \dontrun{
#' dfCliente %>% mutate(dataFim = !!DbDataUltimoDia(dataCadastro))
#' }
#'
#' @export
DbDataUltimoDia <- function(data){
  
  # Constroi a sintaxe oracle
  query <- glue("LAST_DAY({rlang::enexpr(data)})")
  
  # Retorna query para buscar o ultimo dia de uma data
  return(dbplyr::sql(query))
}
####
## Fim
#