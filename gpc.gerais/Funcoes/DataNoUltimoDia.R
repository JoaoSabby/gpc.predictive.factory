#' @title Posicionar Data no Último Dia do Mês
#'
#' @usage
#' DataNoUltimoDia(data)
#'
#' @description
#' Converte a data para a classe `Date` e a posiciona no último dia do respectivo mês.
#'
#' @details
#' A data é levada primeiro ao dia 1 e, em seguida, ao número de dias do mês
#' (\code{\link[lubridate]{days_in_month}}), o que considera anos bissextos. A
#' conversão usa \code{\link[lubridate]{ymd}}. A função é vetorizada.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(DataNoUltimoDia, code = FALSE),
#'   "DataNoUltimoDia_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(DataNoUltimoDia, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "DataNoUltimoDia_dependencias")`
#'
#' @param data Data ou vetor de datas.
#'
#' @returns Vetor `Date` com o último dia do mês de cada elemento.
#'
#' @seealso \code{\link{DataNoPrimeiroDia}}, \code{\link[lubridate]{ceiling_date}}
#'
#' @references
#' Grolemund, G.; Wickham, H. (2011). Dates and Times Made Easy with lubridate.
#' Journal of Statistical Software, 40(3). \url{https://doi.org/10.18637/jss.v040.i03}
#'
#' @examples
#' DataNoUltimoDia("2024-02-10")
#'
#' @importFrom lubridate day<- days_in_month ymd
#' @export
DataNoUltimoDia <- function(data){
  
  # Ajusta para formato de data
  data <- ymd(data)
  
  # Dia primeiro
  day(data) <- 1L
  
  # Ultimo dia do mes
  day(data) <- days_in_month(data)
  
  # Retorno da funcao
  return(data)
}
####
## Fim
#
