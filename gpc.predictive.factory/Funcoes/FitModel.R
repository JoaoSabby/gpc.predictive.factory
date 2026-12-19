#' @title Ajustar o Modelo Preditivo Final
#'
#' @usage
#' FitModel(splitSet, selectFeaturesFilter, hyperParams)
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Ponto de despacho do ajuste final: chama a implementação do algoritmo configurado na
#' opção `predy_engine_model` e devolve o caminho do arquivo do modelo.
#'
#' @details
#' O único algoritmo disponível é o XGBoost (`FitModelXGBoost()`). O despacho mantém a
#' interface estável para a inclusão de outros algoritmos, cada um em seu próprio
#' arquivo `FitModel<Algoritmo>.R`.
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto e revista na versão 0.2.0 (remoção do
#' LightGBM), em estágio homologado.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(FitModel, prefix = "##", code = FALSE, narrow = TRUE),
#'   "FitModel_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(FitModel, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "FitModel_dependencias")`
#'
#' @param splitSet Nome da tabela em `im` devolvido por `ResampleDataModel()`.
#' @param selectFeaturesFilter Lista devolvida por `SelectFeatures()`.
#' @param hyperParams Lista devolvida por `TuneModel()`.
#'
#' @returns Vetor de caracteres com o caminho do arquivo do modelo (`format = "file"`).
#'
#' @family Modelagem
#'
#' @seealso \code{\link{FitModelXGBoost}}, \code{\link{TuneModel}}
#'
#' @references
#' Chen, T., & Guestrin, C. (2016). XGBoost: A Scalable Tree Boosting System.
#' Proceedings of the 22nd ACM SIGKDD, 785-794.
#' \url{https://doi.org/10.1145/2939672.2939785}
#'
#' @examples
#' \dontrun{
#' fileModel <- FitModel("SPLIT_SET", selectFeaturesFilter, hyperParams)
#' }
#'
#' @importFrom glue glue
#'
#' @export
FitModel <- function(splitSet, selectFeaturesFilter, hyperParams){
  ## Despacho pelo algoritmo
  # Somente XGBoost
  engineModel <- GetOption("predy_engine_model")
  if(engineModel != "xgboost"){
    stop(glue::glue("FitModel: algoritmo nao implementado {engineModel}"), call. = FALSE)
  }
  # Ajuste do modelo pelo algoritmo configurado
  fileModel <- FitModelXGBoost(
    splitSet = splitSet,
    selectFeaturesFilter = selectFeaturesFilter,
    hyperParams = hyperParams
  )

  ## Retorno
  # Retorna o caminho do modelo
  return(fileModel)
}
####
## Fim
#
