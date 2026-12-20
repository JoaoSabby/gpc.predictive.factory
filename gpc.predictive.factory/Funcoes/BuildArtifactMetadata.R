#' @title Montar os Metadados de Instância de um Artefato
#'
#' @usage
#' BuildArtifactMetadata(
#'   artifactObject,
#'   nodeName,
#'   contentBytes,
#'   artifactContract,
#'   pacotes,
#'   durationSeconds = 0
#' )
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Monta o documento `CONTENT_METADATA` de um artefato de `ML_MODEL_ARTIFACT`, que
#' liga a instância ao contrato do seu tipo e registra integridade, linhagem,
#' proveniência e composição de software.
#'
#' @details
#' O documento segue o schema `predictive_factory_artifact_instance_metadata_schema_v1`
#' e contém:
#'
#' | Bloco | Conteúdo | Padrão |
#' |---|---|---|
#' | `contract_ref` | objeto, `contract_id` e `contract_version` do contrato | meta-contrato |
#' | `content_sha256`, `byte_length` | resumo SHA-256 e tamanho do conteúdo | FIPS 180-4 |
#' | `execution_metrics` | duração do node no `targets` | |
#' | `lineage_openlineage` | evento `COMPLETE` do node | OpenLineage 2.0.2 |
#' | `provenance_and_bom.slsa_provenance` | sujeito com o resumo e parâmetros | SLSA 1.0 |
#' | `provenance_and_bom.cyclonedx_bom` | pacotes R e versões lidas na execução | CycloneDX 1.6 |
#'
#' As versões dos pacotes são lidas por `utils::packageVersion()` no momento da
#' execução, o que torna o BOM fiel ao ambiente que produziu o artefato.
#'
#' O identificador do modelo não entra no documento: o artefato é publicado durante o
#' grafo, com o ID provisório, e a própria linha de `ML_MODEL_ARTIFACT` já o identifica por
#' `ID_ML_MODEL_REGISTRY`, que `AssignIdentifiers_ML_IM()` troca pelo definitivo.
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.2.0 do projeto, extraída de
#' `Publish_ML_MODEL_ARTIFACT()`, em estágio homologado.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(BuildArtifactMetadata, prefix = "##", code = FALSE, narrow = TRUE),
#'   "BuildArtifactMetadata_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(BuildArtifactMetadata, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "BuildArtifactMetadata_dependencias")`
#'
#' @param artifactObject Nome do tipo de artefato em `ML_LIBRARY_ARTIFACT`
#'   (ex.: `"SELECT_FEATURES_FILTER"`).
#' @param nodeName Nome do node do `targets`, em snake_case.
#' @param contentBytes Vetor `raw` com o conteúdo gravado.
#' @param artifactContract Lista com o contrato do tipo de artefato
#'   (`ARTIFACT_CONTRACT` convertido por `jsonlite::fromJSON()`).
#' @param pacotes Vetor de caracteres com os pacotes R do BOM.
#' @param durationSeconds Duração do node, em segundos (padrão: `0`).
#'
#' @returns Vetor de caracteres de comprimento 1 com o documento JSON.
#'
#' @family Publicação do Modelo
#'
#' @seealso \code{\link{InsertModelArtifact}}, \code{\link{GenerateUUIDv7}}
#'
#' @references
#' OpenLineage. Object Model and RunEvent specification 2.0.2.
#' \url{https://openlineage.io/spec/2-0-2/OpenLineage.json}
#'
#' SLSA. Provenance v1.0.
#' \url{https://slsa.dev/spec/v1.0/provenance}
#'
#' Ecma International (2024). ECMA-424: CycloneDX Bill of Materials Specification.
#' \url{https://ecma-international.org/publications-and-standards/standards/ecma-424/}
#'
#' @examples
#' \dontrun{
#' BuildArtifactMetadata(
#'   artifactObject = "SELECT_FEATURES_FILTER",
#'   nodeName = "select_features_filter",
#'   contentBytes = charToRaw("{}"),
#'   artifactContract = contrato,
#'   pacotes = c("targets", "duckdb")
#' )
#' }
#'
#' @importFrom digest digest
#' @importFrom jsonlite toJSON
#' @importFrom utils packageVersion
#'
#' @export
BuildArtifactMetadata <- function(
    artifactObject,
    nodeName,
    contentBytes,
    artifactContract,
    pacotes,
    durationSeconds = 0
){
  ## Integridade e instante
  # Resumo SHA-256 do conteudo e data no formato RFC 3339
  hash <- digest::digest(contentBytes, algo = "sha256", serialize = FALSE)
  agora <- sub("(\\d{2})(\\d{2})$", "\\1:\\2", format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"))

  ## Componentes CycloneDX
  # Versoes dos pacotes lidas na execucao
  versoes <- vapply(lapply(pacotes, utils::packageVersion), as.character, character(1L))
  componentes <- data.frame(
    type = "library",
    name = pacotes,
    version = versoes,
    purl = paste0("pkg:cran/", pacotes, "@", versoes)
  )

  ## Documento de metadados
  # Referencia ao contrato, linhagem, proveniencia e BOM
  metadados <- list(
    contract_ref = list(
      artifact_object = artifactObject,
      contract_id = artifactContract$contract_identity$contract_id,
      contract_version = artifactContract$contract_identity$contract_version
    ),
    content_sha256 = hash,
    byte_length = length(contentBytes),
    created_at = agora,
    node_name = nodeName,
    execution_metrics = list(duration_seconds = durationSeconds, memory_mb = 0, status = "COMPLETED"),
    lineage_openlineage = list(
      eventType = "COMPLETE",
      eventTime = agora,
      producer = "urn:predictive-factory:producer:r-predictive-factory",
      schemaURL = "https://openlineage.io/spec/2-0-2/OpenLineage.json#/$defs/RunEvent",
      run = list(runId = GenerateUUIDv7()),
      job = list(namespace = "predictive_factory", name = nodeName),
      inputs = list(),
      outputs = list(list(namespace = "duckdb", name = "ML_MODEL_ARTIFACT"))
    ),
    provenance_and_bom = list(
      slsa_provenance = list(
        `_type` = "https://in-toto.io/Statement/v1",
        predicateType = "https://slsa.dev/provenance/v1",
        subject = list(list(name = artifactObject, digest = list(sha256 = hash))),
        predicate = list(
          buildDefinition = list(
            buildType = "urn:predictive-factory:build:targets",
            externalParameters = list(node = nodeName)
          ),
          runDetails = list(
            builder = list(id = "urn:predictive-factory:builder:r"),
            metadata = list(invocationId = GenerateUUIDv7(), startedOn = agora)
          )
        )
      ),
      cyclonedx_bom = list(
        bomFormat = "CycloneDX",
        specVersion = "1.6",
        serialNumber = paste0("urn:uuid:", GenerateUUIDv7()),
        version = 1L,
        metadata = list(
          timestamp = agora,
          component = list(
            type = "data",
            name = artifactObject,
            version = artifactContract$contract_identity$artifact_version
          )
        ),
        components = componentes
      )
    )
  )

  ## Retorno
  # Retorna o documento serializado
  return(as.character(jsonlite::toJSON(metadados, auto_unbox = TRUE, digits = NA, null = "null")))
}
####
## Fim
#
