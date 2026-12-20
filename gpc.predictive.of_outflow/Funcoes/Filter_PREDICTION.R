#' @title Filtrar as Predições do OF_OUTFLOW
#'
#' @usage
#' Filter_PREDICTION(
#'   predictionScores,
#'   table_TARGET,
#'   dataTargetLimit
#' )
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Remove das predições os clientes que já tiveram o primeiro consentimento de Open Finance
#' de saída até `dataTargetLimit`: o evento não se repete, e esses clientes não podem mais
#' converter.
#'
#' @details
#' 1. lê de `OF_HIST_PRIMEIRO_CONSENT_OUTFLOW` os clientes com `PRIMEIRO_CONSENT_OUTFLOW` até
#'     `dataTargetLimit`, o último dia do mês de referência, com a data como bind variable;
#' 1. devolve `predictionScores` sem esses clientes.
#'
#' É chamada pelo node `predictionResults` de `BuildPipelinePrediction()`, que só existe
#' quando a learning task define esta função. O argumento `table_TARGET` não é usado no
#' corpo: ele cria a dependência do node `table_TARGET`, cujo `Generate_TARGET()` atualiza
#' o histórico até a data de referência antes do filtro.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(Filter_PREDICTION, prefix = "##", code = FALSE,
#'   narrow = TRUE), "Filter_PREDICTION_fluxo")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.2.0 da learning task, em estágio homologado.
#'
#' @param predictionScores Tibble com `SEQUENCIA_CLIENTE`, `TARGET_PRED` e `TARGET_PROB`,
#'   devolvida por `PredictModel()`.
#' @param table_TARGET Nome da tabela do target, usado só como dependência.
#' @param dataTargetLimit Último dia do mês de referência.
#'
#' @returns Tibble `predictionScores` sem os clientes que já consentiram.
#'
#' @family Learning Task
#'
#' @seealso \code{\link{BuildPipelinePrediction}}, \code{\link{Generate_TARGET}}
#'
#' @examples
#' \dontrun{
#' Filter_PREDICTION(
#'   predictionScores = predictionScores,
#'   table_TARGET = "IM_ML_TARGET_OF_OUTFLOW",
#'   dataTargetLimit = "2026-09-30"
#' )
#' }
#'
#' @importFrom DBI dbGetQuery
#' @importFrom dplyr filter
#' @importFrom stringr str_c
#' @importFrom tibble tibble
#'
#' @export
Filter_PREDICTION <- function(predictionScores, table_TARGET, dataTargetLimit){

  ## Clientes que ja consentiram
  # Primeiro consentimento ate o fim do mes de referencia
  # A data vai como bind variable (:1), em texto convertido por TO_DATE: um Date ou
  # POSIXct ligado pelo ROracle sofre o deslocamento do fuso da sessao
  clientesConvertidos <- DBI::dbGetQuery(
    conn = ConexaoDB(),
    statement = stringr::str_c(
      "SELECT SEQUENCIA_CLIENTE FROM OF_HIST_PRIMEIRO_CONSENT_OUTFLOW ",
      "WHERE PRIMEIRO_CONSENT_OUTFLOW <= TO_DATE(:1, 'YYYY-MM-DD')"
    ),
    data = tibble::tibble(dataTargetLimit = as.character(as.Date(dataTargetLimit)))
  )$SEQUENCIA_CLIENTE

  ## Predicoes restantes
  # Remove os clientes que nao podem mais ter o evento
  predictionScores <- predictionScores |>
    filter(
      !(SEQUENCIA_CLIENTE %in% clientesConvertidos)
    )

  ## Retorno
  # Retorna as predicoes filtradas
  return(predictionScores)
}
####
## Fim
#
