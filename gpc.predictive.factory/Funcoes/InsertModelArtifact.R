#' @title Gravar uma Instância de Artefato do Modelo
#'
#' @usage
#' InsertModelArtifact(
#'   modelRegistry,
#'   artifactObject,
#'   nodeName,
#'   content,
#'   pacotes,
#'   durationSeconds = 0
#' )
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Grava em `im.ML_MODEL_ARTIFACT` uma instância de artefato do modelo: o conteúdo na
#' coluna correspondente ao armazenamento do tipo de artefato, o resumo SHA-256 e os
#' metadados de instância.
#'
#' @details
#' O tipo de artefato é localizado em `dk.ML_LIBRARY_ARTIFACT` por `ARTIFACT_OBJECT`. A
#' coluna de destino é `CONTENT_<ARTIFACT_STORAGE>`:
#'
#' | `ARTIFACT_STORAGE` | Coluna | Uso |
#' |---|---|---|
#' | `JSON` | `CONTENT_JSON` | documentos e tabelas em JSON |
#' | `TEXT` | `CONTENT_TEXT` | relatórios em HTML (`VARCHAR` no DuckDB, `CLOB` no Oracle) |
#' | `RAW` | `CONTENT_RAW` | arquivos binários sem compressão (ex.: PDF) |
#' | `RAW_COMPRESS` | `CONTENT_RAW_COMPRESS` | modelo serializado e compactado |
#'
#' A restrição `CK_ML_MODEL_ARTIFACT_CONTENT` exige exatamente uma coluna de conteúdo
#' preenchida.
#'
#' Fluxo:
#'
#' 1. Lê o identificador, o armazenamento e o contrato do tipo de artefato.
#' 1. Converte `content` em bytes: `raw` é mantido; texto (JSON ou HTML) é codificado
#'    em UTF-8.
#' 1. Monta os metadados com `BuildArtifactMetadata()`.
#' 1. Substitui a instância anterior do mesmo modelo e tipo e insere a nova.
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.2.0 do projeto, extraída de
#' `Publish_ML_MODEL_ARTIFACT()`, em estágio homologado.
#'
#' @section Efeitos Colaterais:
#' - substitui uma linha em `im.ML_MODEL_ARTIFACT`.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(InsertModelArtifact, prefix = "##", code = FALSE, narrow = TRUE),
#'   "InsertModelArtifact_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(InsertModelArtifact, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "InsertModelArtifact_dependencias")`
#'
#' @param modelRegistry Inteiro com o identificador do modelo.
#' @param artifactObject Nome do tipo de artefato em `ML_LIBRARY_ARTIFACT`.
#' @param nodeName Nome do node do `targets`, em snake_case.
#' @param content Vetor `raw` (modelo serializado ou PDF) ou texto (JSON ou HTML) de
#'   comprimento 1.
#' @param pacotes Vetor de caracteres com os pacotes R do BOM.
#' @param durationSeconds Duração do node, em segundos (padrão: `0`).
#'
#' @returns Vetor de caracteres, invisível, com o resumo SHA-256 do conteúdo.
#'
#' @family Publicação do Modelo
#'
#' @seealso \code{\link{BuildArtifactMetadata}}, \code{\link{Publish_ML_MODEL_ARTIFACT}},
#'   \code{\link{Publish_ML_MODEL_ARTIFACT_LOG}}
#'
#' @references
#' NIST (2015). FIPS 180-4: Secure Hash Standard (SHS).
#' \url{https://doi.org/10.6028/NIST.FIPS.180-4}
#'
#' @examples
#' \dontrun{
#' InsertModelArtifact(
#'   modelRegistry = 0L,
#'   artifactObject = "SELECT_FEATURES_FILTER",
#'   nodeName = "select_features_filter",
#'   content = jsonlite::toJSON(selectFeaturesFilter, auto_unbox = TRUE),
#'   pacotes = c("targets", "duckdb")
#' )
#' }
#'
#' @importFrom blob as_blob
#' @importFrom DBI dbGetQuery dbExecute
#' @importFrom digest digest
#' @importFrom duckdb duckdb_register duckdb_unregister
#' @importFrom glue glue
#' @importFrom jsonlite fromJSON
#' @importFrom uuid UUIDgenerate
#'
#' @export
InsertModelArtifact <- function(
    modelRegistry,
    artifactObject,
    nodeName,
    content,
    pacotes,
    durationSeconds = 0
){
  ## Tipo de artefato
  # Identificador, armazenamento e contrato
  tipoArtefato <- DBI::dbGetQuery(
    conn = DuckdbConnection(),
    statement = DuckdbBindParams("
      SELECT ID_ML_LIBRARY_ARTIFACT, CAST(ARTIFACT_STORAGE AS VARCHAR) AS ARTIFACT_STORAGE,
        decode(ARTIFACT_CONTRACT) AS ARTIFACT_CONTRACT
      FROM dk.ML_LIBRARY_ARTIFACT WHERE ARTIFACT_OBJECT = ?
    ", list(artifactObject))
  )
  # Interrompe quando o tipo de artefato nao esta cadastrado
  if(nrow(tipoArtefato) == 0L){
    stop(glue::glue("Artefato {artifactObject} nao cadastrado em ML_LIBRARY_ARTIFACT"), call. = FALSE)
  }

  ## Conteudo e metadados
  # Bytes do conteudo
  bytes <- if(is.raw(content)) content else charToRaw(enc2utf8(as.character(content)))
  # Metadados de instancia
  metadados <- BuildArtifactMetadata(
    artifactObject = artifactObject,
    nodeName = nodeName,
    contentBytes = bytes,
    artifactContract = jsonlite::fromJSON(tipoArtefato$ARTIFACT_CONTRACT[1L], simplifyVector = FALSE),
    pacotes = pacotes,
    durationSeconds = durationSeconds
  )
  # Coluna de destino conforme o armazenamento do tipo
  colunaConteudo <- paste0("CONTENT_", tipoArtefato$ARTIFACT_STORAGE[1L])

  # Texto vai para CONTENT_TEXT (VARCHAR) decodificado de UTF-8; os demais, em bytes
  isTexto <- colunaConteudo == "CONTENT_TEXT"
  expressaoConteudo <- "CONTENT"
  if(isTexto){
    expressaoConteudo <- "decode(CONTENT)"
  }

  # Texto so e gravado se for UTF-8 valido e sem caractere nulo, para o CLOB do Oracle
  # devolver os mesmos bytes (e o mesmo CONTENT_HASH256)
  isTextoValido <- stringi::stri_enc_isutf8(bytes) && !any(bytes == as.raw(0L))
  if(isTexto && !isTextoValido){
    cli::cli_abort("O artefato {artifactObject} não é texto UTF-8 válido sem caractere nulo e não pode ir para CONTENT_TEXT.")
  }

  ## Gravacao
  # Substitui a instancia anterior do mesmo modelo e tipo
  DBI::dbExecute(
    conn = DuckdbConnection(),
    statement = DuckdbBindParams("DELETE FROM im.ML_MODEL_ARTIFACT WHERE ID_ML_MODEL_REGISTRY = ? AND ID_ML_LIBRARY_ARTIFACT = ?", list(as.integer(modelRegistry), as.integer(tipoArtefato$ID_ML_LIBRARY_ARTIFACT[1L])))
  )
  # Registra a linha do artefato como tabela local: o conteudo binario (modelo,
  # relatorios) segue sem conversao em literal, pois o Quack nao aceita parametros
  tabelaLocal <- paste0("artefato_", gsub("-", "_", uuid::UUIDgenerate()))
  duckdb::duckdb_register(
    conn = DuckdbConnection(),
    name = tabelaLocal,
    df = tibble::tibble(
      ID_ML_MODEL_REGISTRY = as.integer(modelRegistry),
      ID_ML_LIBRARY_ARTIFACT = as.integer(tipoArtefato$ID_ML_LIBRARY_ARTIFACT[1L]),
      CONTENT_HASH256 = digest::digest(bytes, algo = "sha256", serialize = FALSE),
      CONTENT_METADATA = blob::as_blob(list(charToRaw(enc2utf8(metadados)))),
      CONTENT = blob::as_blob(list(bytes))
    )
  )
  on.exit(duckdb::duckdb_unregister(DuckdbConnection(), tabelaLocal), add = TRUE)
  # Grava o artefato com o conteudo e o metadado do contrato
  DBI::dbExecute(
    conn = DuckdbConnection(),
    statement = glue::glue("
      INSERT INTO im.ML_MODEL_ARTIFACT
        (ID_ML_MODEL_REGISTRY, ID_ML_LIBRARY_ARTIFACT, CONTENT_HASH256, CONTENT_METADATA, {colunaConteudo})
      SELECT ID_ML_MODEL_REGISTRY, ID_ML_LIBRARY_ARTIFACT, CONTENT_HASH256, CONTENT_METADATA,
        {expressaoConteudo}
      FROM {tabelaLocal}
    ")
  )

  ## Retorno
  # Retorna o resumo do conteudo
  return(invisible(digest::digest(bytes, algo = "sha256", serialize = FALSE)))
}
####
## Fim
#
