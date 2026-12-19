#' @title Calcular a Quantidade de Meses entre Duas Datas
#'
#' @usage
#' QtdMeses(dataInicial, dataFinal)
#'
#' @description
#' Calcula a quantidade de meses de calendário entre duas datas, contando o mês
#' inicial e o mês final.
#'
#' @details
#' O cálculo é \eqn{12 (a_f - a_i) + (m_f - m_i) + 1}, em que \eqn{a} e \eqn{m} são o
#' ano e o mês de cada data; o dia não interfere. Datas no mesmo mês resultam em 1.
#' Quando uma das datas é `NA`, retorna `NA`; quando a data final é anterior à
#' inicial, gera erro.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(QtdMeses, code = FALSE),
#'   "QtdMeses_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(QtdMeses, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "QtdMeses_dependencias")`
#'
#' @param dataInicial Data inicial (`Date` ou texto aceito por
#'   \code{\link[lubridate]{ymd}}), de comprimento 1.
#' @param dataFinal Data final, no mesmo formato, de comprimento 1.
#'
#' @returns Inteiro com a quantidade de meses, ou `NA`.
#'
#' @seealso \code{\link{DataNoPrimeiroDia}}, \code{\link{DataNoUltimoDia}}
#'
#' @references
#' Grolemund, G.; Wickham, H. (2011). Dates and Times Made Easy with lubridate.
#' Journal of Statistical Software, 40(3). \url{https://doi.org/10.18637/jss.v040.i03}
#'
#' @examples
#' QtdMeses("2024-01-01", "2024-12-01")
#' QtdMeses("2024-01-01", "2024-01-31")
#'
#' @importFrom lubridate month year ymd
#' @export
QtdMeses <- function(dataInicial, dataFinal){
 
  #### Valida parametros ####
  if(missing("dataInicial")){
    ErroParametroNaoInformado("dataInicial")
  }
  # Valida a data final
  if(missing("dataFinal")){
    ErroParametroNaoInformado("dataFinal")
  }
  # Uma data ausente resulta em NA
  if(is.na(dataInicial) || is.na(dataFinal)){
    # Retorno da funcao
    return(NA)
  }
  # A data final nao pode ser anterior a inicial
  if(dataFinal < dataInicial){
    stop("Data final nao pode ser inferior a data inicial!")
  }

  # Quantidade de meses de calendario, contando o mes inicial e o final
  dataInicial <- ymd(dataInicial)
  dataFinal <- ymd(dataFinal)
  meses <- as.integer(12L * (year(dataFinal) - year(dataInicial)) + month(dataFinal) - month(dataInicial) + 1L)

  # Retorno da funcao
  return(meses) 
}
####
## Fim
#
