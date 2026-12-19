#' @title Gerar um Identificador UUID Versão 7
#'
#' @usage
#' GenerateUUIDv7()
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Gera um identificador UUID na versão 7 (RFC 9562), ordenável pelo instante de
#' criação, usado nos identificadores de execução dos metadados de artefatos
#' (`runId` do OpenLineage, `invocationId` do SLSA e `serialNumber` do CycloneDX).
#'
#' @details
#' O UUIDv7 ocupa 128 bits, distribuídos como:
#'
#' | Bits | Conteúdo |
#' |---|---|
#' | 48 | instante Unix em milissegundos |
#' | 4 | versão (`0111`) |
#' | 12 | aleatórios |
#' | 2 | variante (`10`) |
#' | 62 | aleatórios |
#'
#' O instante é obtido de `Sys.time()`; os bits aleatórios, de `sample()`. A
#' ordenação lexicográfica dos identificadores acompanha a ordem de criação, o que
#' favorece índices e a leitura cronológica dos metadados.
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.2.0 do projeto, extraída de
#' `Publish_ML_MODEL_ARTIFACT()`, em estágio homologado.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(GenerateUUIDv7, prefix = "##", code = FALSE, narrow = TRUE),
#'   "GenerateUUIDv7_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(GenerateUUIDv7, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "GenerateUUIDv7_dependencias")`
#'
#' @returns Vetor de caracteres de comprimento 1 com o UUID no formato canônico de
#'   36 caracteres.
#'
#' @family Publicação do Modelo
#'
#' @seealso \code{\link{BuildArtifactMetadata}}
#'
#' @references
#' Davis, K., Peabody, B., & Leach, P. (2024). RFC 9562: Universally Unique
#' IDentifiers (UUIDs). IETF.
#' \url{https://www.rfc-editor.org/rfc/rfc9562}
#'
#' @examples
#' GenerateUUIDv7()
#'
#' @export
GenerateUUIDv7 <- function(){
  ## Instante em milissegundos
  # Primeiros 48 bits do identificador
  ms <- floor(as.numeric(Sys.time()) * 1000)
  tempo <- sprintf("%06x%06x", floor(ms / 2^24), ms %% 2^24)

  ## Bits aleatorios e variante
  # Sorteia 18 digitos hexadecimais e o digito da variante
  aleatorio <- paste(sample(c(0:9, letters[1:6]), 18L, replace = TRUE), collapse = "")
  variante <- sample(c("8", "9", "a", "b"), 1L)

  ## Montagem
  # Formato canonico 8-4-4-4-12
  uuid <- paste0(
    substr(tempo, 1L, 8L), "-", substr(tempo, 9L, 12L), "-7", substr(aleatorio, 1L, 3L), "-",
    variante, substr(aleatorio, 4L, 6L), "-", substr(aleatorio, 7L, 18L)
  )

  ## Retorno
  # Retorna o identificador
  return(uuid)
}
####
## Fim
#
