#' @title Atualizar o Histórico do Primeiro Consentimento de Open Finance Inflow
#'
#' @usage
#' Update_OF_HIST_PRIMEIRO_CONSENT_INFLOW(dataReferencia)
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Mantém no Oracle Database a tabela `OF_HIST_PRIMEIRO_CONSENT_INFLOW`, com a data do
#' primeiro consentimento autorizado de Open Finance de entrada (consentimentos recebidos
#' pelo Banrisul) de cada cliente. É a fonte do evento usada por `Generate_TARGET()` da
#' learning task.
#'
#' @details
#' 1. verifica se a tabela existe e já possui consentimentos a partir de `dataReferencia`;
#'     nesse caso, encerra sem reprocessar; a tabela inexistente (primeira execução) conta
#'     como desatualizada;
#' 1. lê `RECEPT_CONSENTIMENTO_CLI_BTO` com `COD_SITUACAO_CONSENTIMENTO = 1`
#'    (`AUTHORISED`);
#' 1. calcula, por `SEQUENCIA_CLIENTE`, a menor `DATA_REFERENCIA`
#'     (`PRIMEIRO_CONSENT_INFLOW`);
#' 1. recria a tabela por `DbCreateTableFromQuery()`;
#' 1. interrompe com erro se, mesmo recriada, a tabela não tiver consentimentos a partir de
#'     `dataReferencia`: o mês ainda não foi carregado em `RECEPT_CONSENTIMENTO_CLI_BTO`, e o
#'     target sairia com positivos a menos.
#'
#' Como o evento é o primeiro consentimento, cada cliente tem no máximo uma data; um
#' cliente positivo em uma janela de target não volta a ser positivo em janelas
#' posteriores.
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 da learning task, em estágio homologado.
#'
#' @section Efeitos Colaterais:
#' - recria a tabela `OF_HIST_PRIMEIRO_CONSENT_INFLOW` no Oracle quando desatualizada.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(Update_OF_HIST_PRIMEIRO_CONSENT_INFLOW,
#'   prefix = "##", code = FALSE, narrow = TRUE),
#'   "Update_OF_HIST_PRIMEIRO_CONSENT_INFLOW_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(Update_OF_HIST_PRIMEIRO_CONSENT_INFLOW, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "Update_OF_HIST_PRIMEIRO_CONSENT_INFLOW_dependencias")`
#'
#' @param dataReferencia Data a partir da qual a existência de consentimentos indica
#'   que a tabela já está atualizada.
#'
#' @returns `TRUE`, invisível. Interrompe com erro quando o mês de `dataReferencia` não
#'   tem consentimentos na origem.
#'
#' @family Learning Task
#'
#' @seealso \code{\link{Generate_TARGET}}
#'
#' @references
#' Banco Central do Brasil. Open Finance Brasil.
#' \url{https://www.bcb.gov.br/estabilidadefinanceira/openfinance}
#'
#' @examples
#' \dontrun{
#' Update_OF_HIST_PRIMEIRO_CONSENT_INFLOW(as.Date("2026-09-30"))
#' }
#'
#' @export
Update_OF_HIST_PRIMEIRO_CONSENT_INFLOW <- function(dataReferencia){

  ## Situacao do historico
  # Tabela inexistente (primeira execucao) conta como historico desatualizado
  existeTabela <- dbExistsTable(
    conn = ConexaoDB(),
    name = "OF_HIST_PRIMEIRO_CONSENT_INFLOW"
  )

  # Verifica se ja possui registros na data referencia
  existeRegistro <- FALSE
  if(existeTabela){
    existeRegistro <- Db("OF_HIST_PRIMEIRO_CONSENT_INFLOW") |>
      filter(
        (PRIMEIRO_CONSENT_INFLOW >= dataReferencia)
      ) |>
      DbExists()
  }

  # Se tabela ja esta carregada na data de referencia
  if(existeRegistro){
    return(invisible(TRUE))
  }

  ## Recriacao do historico
  # Primeiro consentimento autorizado de cada cliente; o summarise ja deixa uma linha
  # por cliente
  Db("RECEPT_CONSENTIMENTO_CLI_BTO") |>
    filter(
      (COD_SITUACAO_CONSENTIMENTO == 1L) # AUTHORISED
    ) |>
    group_by(SEQUENCIA_CLIENTE) |>
    summarise(
      PRIMEIRO_CONSENT_INFLOW = min(DATA_REFERENCIA, na.rm = TRUE)
    ) |>
    ungroup() |>
    DbCast(
      SEQUENCIA_CLIENTE = DbCastTo_SEQUENCIA_CLIENTE(),
      PRIMEIRO_CONSENT_INFLOW = DbCastToDate()
    ) |>
    DbCreateTableFromQuery("OF_HIST_PRIMEIRO_CONSENT_INFLOW")

  ## Conferencia do mes de referencia
  # Sem consentimento a partir da data de referencia, a origem ainda nao tem o mes
  existeRegistro <- Db("OF_HIST_PRIMEIRO_CONSENT_INFLOW") |>
    filter(
      (PRIMEIRO_CONSENT_INFLOW >= dataReferencia)
    ) |>
    DbExists()

  # Interrompe para nao gerar target com positivos a menos
  if(!existeRegistro){
    cli::cli_abort(
      "Mês de {dataReferencia} ainda não carregado em RECEPT_CONSENTIMENTO_CLI_BTO."
    )
  }

  ## Retorno
  # Retorna sucesso
  return(invisible(TRUE))
}
####
## Fim
#
