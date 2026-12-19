#' @title Cálculo de Idade em Anos para Banco de Dados Oracle
#'
#' @usage DbIdadeAnos(dataNascimento, dataBase)
#'
#' @description
#' A função \code{DbIdadeAnos} calcula a idade exata de um indivíduo em anos completos,
#' recebendo a data de nascimento e uma data limite de referência. A saída é estruturada
#' para compatibilidade total com o pacote \pkg{dbplyr}.
#'
#' @details
#' A relação matemática convertida em linguagem de consulta estruturada define-se por:
#'
#' \deqn{Idade = \lfloor \frac{\text{MONTHS\_BETWEEN}(D_{ref}, D_{nasc})}{12} \rfloor}
#'
#' O resultado da operação sofre conversão por \code{CAST} para \code{NUMBER(3)},
#' comportando de maneira nativa o valor \code{NULL}. A função identifica se a data
#' base provém de outra rotina aninhada, como \code{DbDataUltimoDia}, e força sua 
#' avaliação no ambiente R.
#'
#' @param dataNascimento Coluna ou expressão apontando a data de nascimento.
#' @param dataBase Coluna ou expressão informando a data final limite do cálculo.
#'
#' @return Objeto da classe \code{sql} contendo a instrução em texto formatado.
#'
#' @seealso \code{\link{DbDataUltimoDia}}
#'
#' @references
#' Oracle. (2023). \textit{Oracle Database SQL Reference}. Oracle Corporation.
#'
#' @examples
#' \dontrun{
#' dfCliente %>%
#'   mutate(
#'     IDADE = !!DbIdadeAnos(dataNascimento, DbDataUltimoDia(data))
#'   )
#' }
#'
#' @export
DbIdadeAnos <- function(dataNascimento, dataBase){
  
  # Captura de expressoes nao avaliadas
  colNasc <- as.character(substitute(dataNascimento))
  colBase <- as.character(substitute(dataBase))
  
  # Tratamento da variavel de data base com suporte a chamadas aninhadas
  if(any(unlist(sapply(ls(), function(x, colNasc) {str_detect(colNasc, x)}, colNasc)))){
    # Avalia a funcao aninhada dentro do proprio r antes do envio ao banco
    strNasc <- as.character(eval(colNasc))
  } else {
    strNasc <- as.character(colNasc)
  }
  
  # Tratamento da variavel de data base com suporte a chamadas aninhadas
  if(any(unlist(sapply(ls(), function(x, colBase) {str_detect(colBase, x)}, colBase)))){
    # Avalia a funcao aninhada dentro do proprio r antes do envio ao banco
    strBase <- as.character(eval(colBase))
  } else {
    strBase <- colBase
  }
  
  # Montagem final da query com truncamento e precisao numerica
  query <- sprintf(
    "CAST(TRUNC(MONTHS_BETWEEN(%s, %s) / 12) AS NUMBER(3))",
    strBase, strNasc
  )
  
  # Retorna query que calcula anos de idade
  return(dbplyr::sql(query))
}
####
## Fim
# 