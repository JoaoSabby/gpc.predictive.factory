#' @title Posicionar Data no Primeiro Dia do Mês
#'
#' @usage
#' DataNoPrimeiroDia(data)
#'
#' @description
#' Converte a data para a classe `Date` e a posiciona no primeiro dia do respectivo mês.
#'
#' @details
#' A conversão usa \code{\link[lubridate]{ymd}}, que aceita objetos `Date` e textos no
#' formato ano, mês e dia (ex.: `"2026-01-15"` ou `"20260115"`). A função é vetorizada.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(DataNoPrimeiroDia, code = FALSE),
#'   "DataNoPrimeiroDia_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(DataNoPrimeiroDia, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "DataNoPrimeiroDia_dependencias")`
#'
#' @param data Data ou vetor de datas.
#'
#' @returns Vetor `Date` com o primeiro dia do mês de cada elemento.
#'
#' @seealso \code{\link{DataNoUltimoDia}}, \code{\link[lubridate]{floor_date}}
#'
#' @references
#' Grolemund, G.; Wickham, H. (2011). Dates and Times Made Easy with lubridate.
#' Journal of Statistical Software, 40(3). \url{https://doi.org/10.18637/jss.v040.i03}
#'
#' @examples
#' DataNoPrimeiroDia("2026-01-15")
#'
#' @importFrom lubridate day<- ymd
#' @export
DataNoPrimeiroDia <- function(data){
  
  # Ajusta para formato de data
  data <- ymd(data)
  
  # Dia primeiro
  day(data) <- 1L
  
  # Retorno da funcao
  return(data)
}
####
## Fim
#
