#' @title Ler os Bytes do Primeiro Arquivo de um Arquivo Compactado
#'
#' @usage
#' ReadZipEntryRaw(fileZip)
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Extrai o primeiro arquivo de um `.zip` para a pasta temporária e devolve o seu conteúdo
#' como vetor `raw`. É usada para publicar o modelo XGBoost como bytes UTF-8 do JSON, e
#' não como o contêiner `.zip`, conforme o contrato `FIT_MODEL_XGBOOST_BINARY_LOGISTIC`.
#'
#' @details
#' O contrato registra `raw_format = "json"` e o resumo SHA-256 dos bytes do JSON; a
#' compressão da coluna `CONTENT_RAW_COMPRESS` é feita pelo SecureFile do Oracle Database.
#' Gravar o `.zip` tornaria o conteúdo incompatível com o formato registrado.
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.2.0 do projeto, em estágio homologado.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(ReadZipEntryRaw, prefix = "##", code = FALSE, narrow = TRUE),
#'   "ReadZipEntryRaw_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(ReadZipEntryRaw, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "ReadZipEntryRaw_dependencias")`
#'
#' @param fileZip Caminho do arquivo `.zip`.
#'
#' @returns Vetor `raw` com o conteúdo do primeiro arquivo do `.zip`.
#'
#' @family Publicação do Modelo
#'
#' @seealso \code{\link{Publish_ML_MODEL_ARTIFACT}}, \code{\link{LoadModelXGBoost}}
#'
#' @references
#' XGBoost. Introduction to Model IO.
#' \url{https://xgboost.readthedocs.io/en/stable/tutorials/saving_model.html}
#'
#' @examples
#' \dontrun{
#' bytesModelo <- ReadZipEntryRaw(fileModel)
#' }
#'
#' @importFrom zip unzip zip_list
#'
#' @export
ReadZipEntryRaw <- function(fileZip){
  ## Extracao do primeiro arquivo
  # Descompacta na pasta temporaria
  nomeArquivo <- zip::zip_list(fileZip)$filename[1L]
  zip::unzip(zipfile = fileZip, files = nomeArquivo, exdir = tempdir(), overwrite = TRUE)
  caminho <- file.path(tempdir(), nomeArquivo)

  ## Leitura dos bytes
  # Conteudo integral do arquivo
  bytes <- readBin(con = caminho, what = "raw", n = file.info(caminho)$size)

  ## Retorno
  # Retorna os bytes
  return(bytes)
}
####
## Fim
#
