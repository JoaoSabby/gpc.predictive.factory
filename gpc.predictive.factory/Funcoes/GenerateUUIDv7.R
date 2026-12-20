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
#' O instante é obtido de `Sys.time()`; os bits aleatórios e a variante, de um UUID v4 de
#' `uuid::UUIDgenerate()`, que não usa nem altera o gerador de números aleatórios do R: um
#' `set.seed()` anterior não repete os identificadores nem muda o sorteio seguinte. A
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
#' @importFrom stringr str_remove_all
#' @importFrom uuid UUIDgenerate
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
  # Primeiros 48 bits do identificador, em 12 digitos hexadecimais
  ms <- floor(as.numeric(Sys.time()) * 1000)
  digitosHex <- c(0:9, letters[1:6])
  tempo <- paste(digitosHex[floor(ms / 16^(11:0)) %% 16 + 1], collapse = "")

  ## Bits aleatorios e variante
  # Vem de um UUID v4 do pacote uuid, que nao usa nem altera o gerador do R
  # (sample() mudaria o estado de set.seed() e repetiria os bits entre execucoes)
  hexAleatorio <- stringr::str_remove_all(uuid::UUIDgenerate(use.time = FALSE), "-")
  # Posicoes 13 (versao) e 17 (variante) do v4 ficam fora dos digitos aleatorios
  aleatorio <- paste0(substr(hexAleatorio, 1L, 12L), substr(hexAleatorio, 19L, 24L))
  variante <- substr(hexAleatorio, 17L, 17L)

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
