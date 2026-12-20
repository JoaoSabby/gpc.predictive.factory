#' @title Gerar o Target OF_OUTFLOW
#'
#' @usage
#' Generate_TARGET(
#'   tabelaClientesValidosTreino,
#'   targetModel,
#'   dataReferencia,
#'   dataTargetStart,
#'   dataTargetLimit,
#'   predictionHorizon
#' )
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Gera a tabela in-memory `IM_ML_TARGET_{targetModel}` com o target do modelo de saída de
#' consentimento de Open Finance (`OF_OUTFLOW`): `TARGET` é verdadeiro para o cliente
#' válido cujo primeiro consentimento de saída ocorreu no período do target.
#'
#' @details
#' 1. atualiza o histórico do primeiro consentimento de saída até `dataReferencia`, por
#'     meio de `Update_OF_HIST_PRIMEIRO_CONSENT_OUTFLOW()`;
#' 1. exclui os clientes válidos de treino com `PRIMEIRO_CONSENT_OUTFLOW` anterior a
#'     `dataTargetStart`: o primeiro consentimento não se repete, e esses clientes não
#'     podem mais ser positivos;
#' 1. une os clientes válidos restantes aos clientes com `PRIMEIRO_CONSENT_OUTFLOW` entre
#'     `dataTargetStart` e `dataTargetLimit`;
#' 1. atribui `TARGET = 1` a esses clientes e `0` aos demais;
#' 1. registra em `EVENT_DATE` o primeiro mês do evento na janela, para os positivos, e a
#'     própria `dataReferencia`, para os negativos; `EVENT_DATE` é truncada ao primeiro
#'     dia do mês, pois o evento ocorre uma única vez por cliente; como `TRUNC` já devolve
#'     `DATE`, `EVENT_DATE` não passa por `DbCastToDate()`, cujo `TO_DATE` converteria a
#'     data em texto pelo `NLS_DATE_FORMAT` da sessão antes de interpretá-la;
#' 1. grava `SEQUENCIA_CLIENTE`, `DATA_REFERENCIA_TARGET`, `HORIZONTE_PREDITIVO`, `TARGET`
#'     e `EVENT_DATE` com `DbCreateTableMemoryFromQuery()`.
#'
#' `dataReferencia`, `dataTargetStart` e `dataTargetLimit` entram na query como variáveis do
#' bloco PL/SQL do CTAS, por `DbBindVariables()`, e não como literais montados no R.
#'
#' É chamada pelo node `table_TARGET` de `BuildPipelineHistoricalData()`,
#' na Predictive Factory. Cada learning task define a sua `Generate_TARGET()`, a função
#' obrigatória da learning task; `Filter_PREDICTION()` é a única outra, opcional.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(Generate_TARGET, prefix = "##", code = FALSE,
#'   narrow = TRUE), "Generate_TARGET_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(Generate_TARGET, max_depth = 2,
#'   show_imports = "packages", lines = FALSE), "Generate_TARGET_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto, em estágio homologado.
#'
#' @section Efeitos Colaterais:
#' - atualiza a tabela `OF_HIST_PRIMEIRO_CONSENT_OUTFLOW` no Oracle;
#' - remove, se existir, e recria a tabela `IM_ML_TARGET_{targetModel}` no Oracle.
#'
#' @param tabelaClientesValidosTreino Nome da tabela de clientes válidos de treino,
#'   produzida por `DefineValidCustomers()`.
#' @param targetModel Nome do target, em maiúsculas.
#' @param dataReferencia Data de referência do target de treino.
#' @param dataTargetStart Data inicial do período do target.
#' @param dataTargetLimit Data final do período do target.
#' @param predictionHorizon Inteiro com o horizonte preditivo, em meses.
#'
#' @returns Nome da tabela do target no Oracle, invisível.
#'
#' @family Geração do Target
#'
#' @seealso \code{\link{BuildPipelineHistoricalData}},
#'   \code{\link{Update_OF_HIST_PRIMEIRO_CONSENT_OUTFLOW}}
#'
#' @references
#' Brito, J. B. G. et al. (2024). A framework to improve churn prediction performance in
#' retail banking. Financial Innovation, 10, 17.
#' \url{https://doi.org/10.1186/s40854-023-00558-3}
#'
#' @examples
#' \dontrun{
#' Generate_TARGET(
#'   tabelaClientesValidosTreino = "IM_ML_CLIENTES_VALIDOS_TREINO",
#'   targetModel = "OF_OUTFLOW",
#'   dataReferencia = "2026-09-01",
#'   dataTargetStart = "2026-09-01",
#'   dataTargetLimit = "2026-11-30",
#'   predictionHorizon = 3L
#' )
#' }
#'
#' @importFrom dplyr left_join filter distinct transmute coalesce
#' @importFrom stringr str_c
#'
#' @export
Generate_TARGET <- function(
    tabelaClientesValidosTreino,
    targetModel,
    dataReferencia,
    dataTargetStart,
    dataTargetLimit,
    predictionHorizon
){
  ## Nome da tabela
  # Tabela In-Memory do target no Oracle
  nomeTabela <- str_c("IM_ML_TARGET_", targetModel)

  ## Atualizacao do historico de eventos
  # Primeiro consentimento de open finance outflow dos clientes
  Update_OF_HIST_PRIMEIRO_CONSENT_OUTFLOW(dataReferencia)

  ## Variaveis do bloco PL/SQL do CTAS
  # As datas entram na query por DbBindVariables(), o que mantem o SQL
  # renderizado identico entre meses
  bindVariables <- tibble(
    dataReferencia = dataReferencia,
    dataTargetStart = dataTargetStart,
    dataTargetLimit = dataTargetLimit
  )

  ## Montagem do target
  # Exclui quem consentiu antes da janela: o primeiro consentimento nao se repete
  Db(tabelaClientesValidosTreino) |>
    anti_join(
      Db("OF_HIST_PRIMEIRO_CONSENT_OUTFLOW") |>
        filter(
          (PRIMEIRO_CONSENT_OUTFLOW < !!DbBindVariables("dataTargetStart"))
        ),
      by = "SEQUENCIA_CLIENTE"
    ) |>
    # Primeiro mes do evento na janela do target para os positivos
    left_join(
      Db("OF_HIST_PRIMEIRO_CONSENT_OUTFLOW") |>
        filter(
          (PRIMEIRO_CONSENT_OUTFLOW >= !!DbBindVariables("dataTargetStart")),
          (PRIMEIRO_CONSENT_OUTFLOW <= !!DbBindVariables("dataTargetLimit"))
        ) |>
        # O historico ja tem uma linha por cliente
        transmute(
          SEQUENCIA_CLIENTE,
          EVENT_DATE = PRIMEIRO_CONSENT_OUTFLOW,
          TARGET = 1L
        ),
      by = "SEQUENCIA_CLIENTE"
    ) |>
    transmute(
      SEQUENCIA_CLIENTE,
      DATA_REFERENCIA_TARGET = !!DbBindVariables("dataReferencia"),
      HORIZONTE_PREDITIVO = predictionHorizon,
      TARGET = coalesce(TARGET, 0L),
      EVENT_DATE = !!sql(
        str_c("TRUNC(COALESCE(EVENT_DATE, ", DbBindVariables("dataReferencia"), "), 'MM')")
      )
    ) |>
    DbCast(
      SEQUENCIA_CLIENTE = DbCastTo_SEQUENCIA_CLIENTE(),
      DATA_REFERENCIA_TARGET = DbCastToDate(),
      HORIZONTE_PREDITIVO = DbCastToInteger(2L),
      TARGET = DbCastToLogical()
    ) |>
    DbCreateTableMemoryFromQuery(
      nomeTabela = nomeTabela,
      bindVariables = bindVariables
    )

  ## Retorno
  # Retorna o nome da tabela
  return(invisible(nomeTabela))
}
####
## Fim
#
