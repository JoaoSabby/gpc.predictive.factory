#' @title Referenciar Tabela de Amostra do Oracle
#'
#' @usage
#' Adb(tabela, perc = parSys$AdbPerc)
#'
#' @description
#' Atalho para \code{\link{Db}} que referencia a tabela de amostra
#' `AMOSTRA_<perc>_<tabela>` em vez da tabela completa.
#'
#' @details
#' Equivale a `Db(tabela = tabela, percAmostra = perc)`. O percentual padrão vem de
#' `parSys$AdbPerc`. A resolução do nome e a recuperação de falhas de conexão seguem
#' \code{\link{Db}}.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(Adb, code = FALSE),
#'   "Adb_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(Adb, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "Adb_dependencias")`
#'
#' @param tabela Caractere. Prefixo, nome lógico ou nome físico da tabela.
#' @param perc Inteiro entre 1 e 99. Percentual da amostra. Padrão `parSys$AdbPerc`.
#'
#' @returns Objeto `tbl_Oracle` (\pkg{dbplyr}) com a referência preguiçosa à amostra.
#'
#' @seealso \code{\link{Db}}, \code{\link{DbDataMax}}
#'
#' @references
#' Wickham, H.; Girlich, M.; Ruiz, E. dbplyr: A dplyr Back End for Databases.
#' \url{https://dbplyr.tidyverse.org/}
#'
#' @examples
#' \dontrun{
#' amostraClientes <- Adb("CLIENTE", perc = 10L)
#' }
#'
#' @export
Adb <- function(tabela, perc = parSys$AdbPerc){

  # Referencia a tabela de amostra por meio de Db
  conexaoTabela <- Db(tabela = tabela, percAmostra = perc)
  
  return(conexaoTabela)
}
####
## Fim
#
