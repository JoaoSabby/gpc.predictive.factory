#' @title Atualizar o Histórico do Primeiro Consentimento de Open Finance Outflow
#'
#' @usage
#' Update_OF_HIST_PRIMEIRO_CONSENT_OUTFLOW(dataReferencia)
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Mantém no Oracle Database a tabela `OF_HIST_PRIMEIRO_CONSENT_OUTFLOW`, com a data do
#' primeiro consentimento autorizado de Open Finance de saída (consentimentos transmitidos
#' pelo Banrisul) de cada cliente. É a fonte do evento usada por `Generate_TARGET()` da
#' learning task.
#'
#' @details
#' 1. verifica se a tabela já possui consentimentos a partir de `dataReferencia`; nesse
#'     caso, encerra sem reprocessar;
#' 1. lê `TRANSM_CONSENTIMENTO_CLI_BTO` com `SITUACAO_CONSENTIMENTO = 'AUTHORISED'`;
#' 1. calcula, por `SEQUENCIA_CLIENTE`, a menor `DATA_REFERENCIA`
#'     (`PRIMEIRO_CONSENT_OUTFLOW`);
#' 1. recria a tabela por `DbCreateTableFromQuery()`.
#'
#' Como o evento é o primeiro consentimento, cada cliente tem no máximo uma data; um
#' cliente positivo em uma janela de target não volta a ser positivo em janelas
#' posteriores.
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 da learning task, em estágio homologado.
#'
#' @section Efeitos Colaterais:
#' - recria a tabela `OF_HIST_PRIMEIRO_CONSENT_OUTFLOW` no Oracle quando desatualizada.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(Update_OF_HIST_PRIMEIRO_CONSENT_OUTFLOW,
#'   prefix = "##", code = FALSE, narrow = TRUE),
#'   "Update_OF_HIST_PRIMEIRO_CONSENT_OUTFLOW_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(Update_OF_HIST_PRIMEIRO_CONSENT_OUTFLOW, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "Update_OF_HIST_PRIMEIRO_CONSENT_OUTFLOW_dependencias")`
#'
#' @param dataReferencia Data a partir da qual a existência de consentimentos indica
#'   que a tabela já está atualizada.
#'
#' @returns `TRUE`, invisível.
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
#' Update_OF_HIST_PRIMEIRO_CONSENT_OUTFLOW(as.Date("2026-09-30"))
#' }
#'
#' @export
Update_OF_HIST_PRIMEIRO_CONSENT_OUTFLOW <- function(dataReferencia){
  
  # Verifica se ja possui registros na data referencia
  existeRegistro <- Db("OF_HIST_PRIMEIRO_CONSENT_OUTFLOW") |> 
    filter(
      (PRIMEIRO_CONSENT_OUTFLOW >= dataReferencia)
    ) |> 
    DbExists()
  
  # Se tabela ja esta carregada na data de referencia
  if(existeRegistro){
    
    # Retorno invisivel de sucesso
    return(invisible(TRUE))
  }
  
  # Historico de consentimentos de Open Finance outflow
  Db("TRANSM_CONSENTIMENTO_CLI_BTO") |> 
    filter(
      (SITUACAO_CONSENTIMENTO == "AUTHORISED")
    ) |> 
    group_by(SEQUENCIA_CLIENTE) |>
    summarise(
      PRIMEIRO_CONSENT_OUTFLOW = min(DATA_REFERENCIA)
    ) |> 
    ungroup() |> 
    distinct(SEQUENCIA_CLIENTE, PRIMEIRO_CONSENT_OUTFLOW) |> 
    DbCast(
      SEQUENCIA_CLIENTE = DbCastTo_SEQUENCIA_CLIENTE(),
      PRIMEIRO_CONSENT_OUTFLOW = DbCastToDate()
    ) |> 
    DbCreateTableFromQuery("OF_HIST_PRIMEIRO_CONSENT_OUTFLOW")
  
  # Retorno invisivel de sucesso
  return(invisible(TRUE))
}
####
## Fim
#
