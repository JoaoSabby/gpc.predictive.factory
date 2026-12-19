#' @title Carregar o Modelo XGBoost do Arquivo Compactado
#'
#' @usage
#' LoadModelXGBoost(fileModel)
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Descompacta o arquivo `predictive_model.zip` produzido por `FitModelXGBoost()` e
#' carrega o modelo JSON como objeto `xgb.Booster`.
#'
#' @details
#' O modelo é gravado no formato JSON do XGBoost, independente de linguagem, o que
#' permite carregá-lo também em Python, Java ou C++. A leitura usa
#' `xgboost::xgb.load.raw()` sobre os bytes do JSON extraído em `tempdir()`.
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.2.0 do projeto, extraída de `EvaluateModel()` e
#' `PredictModel()`, em estágio homologado.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(LoadModelXGBoost, prefix = "##", code = FALSE, narrow = TRUE),
#'   "LoadModelXGBoost_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(LoadModelXGBoost, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "LoadModelXGBoost_dependencias")`
#'
#' @param fileModel Caminho do arquivo `.zip` do modelo.
#'
#' @returns Objeto `xgb.Booster`.
#'
#' @family Modelagem
#'
#' @seealso \code{\link{FitModelXGBoost}}, \code{\link{EvaluateModel}},
#'   \code{\link{PredictModel}}
#'
#' @references
#' XGBoost. Introduction to Model IO.
#' \url{https://xgboost.readthedocs.io/en/stable/tutorials/saving_model.html}
#'
#' @examples
#' \dontrun{
#' modelo <- LoadModelXGBoost(fileModel)
#' }
#'
#' @importFrom xgboost xgb.load.raw
#' @importFrom zip unzip zip_list
#'
#' @export
LoadModelXGBoost <- function(fileModel){
  ## Extracao do JSON
  # Descompacta na pasta temporaria
  zip::unzip(zipfile = fileModel, exdir = tempdir(), overwrite = TRUE)
  caminhoJson <- file.path(tempdir(), basename(zip::zip_list(fileModel)$filename[1L]))

  ## Carga do modelo
  # Le os bytes do JSON e cria o booster
  dataRaw <- readBin(con = caminhoJson, what = "raw", n = file.info(caminhoJson)$size)
  fittedModel <- xgboost::xgb.load.raw(buffer = dataRaw)

  ## Retorno
  # Retorna o modelo
  return(fittedModel)
}
####
## Fim
#
