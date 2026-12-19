#' @title Obter a Maior Data de Referência de uma Tabela
#'
#' @usage
#' DbDataMax(tabela = "HISTORICO_CLIENTE", amostra = FALSE)
#'
#' @description
#' Retorna o maior valor de `DATA_REFERENCIA` da tabela, calculado no Oracle.
#'
#' @details
#' A tabela é referenciada por \code{\link{Db}} ou, com `amostra = TRUE`, por
#' \code{\link{Adb}}. O máximo é calculado no banco (`MAX`, ignorando nulos), coletado
#' e convertido para `Date`.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(DbDataMax, code = FALSE),
#'   "DbDataMax_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(DbDataMax, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "DbDataMax_dependencias")`
#'
#' @param tabela Caractere com o nome da tabela. Padrão `"HISTORICO_CLIENTE"`.
#' @param amostra Lógico. Usa a tabela de amostra.
#'
#' @returns `Date` de comprimento 1 com a maior data de referência.
#'
#' @seealso \code{\link{Db}}, \code{\link{Adb}}
#'
#' @references
#' Wickham, H.; Girlich, M.; Ruiz, E. dbplyr: A dplyr Back End for Databases.
#' \url{https://dbplyr.tidyverse.org/}
#'
#' @examples
#' \dontrun{
#' DbDataMax("HISTORICO_CLIENTE")
#' }
#'
#' @importFrom dplyr pull summarise
#' @importFrom lubridate ymd
#' @export
DbDataMax <- function(tabela = "HISTORICO_CLIENTE", amostra = FALSE){

  # Se esta processando amostra
  if(amostra){
    FuncaoDb <- Adb
  } else {
    FuncaoDb <- Db
  }

  # Coleta a data maxima da tabela
  dbDataMax <- FuncaoDb(tabela) |> 
    summarise(DbDataMax = max(DATA_REFERENCIA, na.rm = TRUE)) |> 
    collect() |> 
    pull(DbDataMax) |> 
    ymd()
  
  # Retorna data maxima
  return(dbDataMax) 
}
####
## Fim
#
