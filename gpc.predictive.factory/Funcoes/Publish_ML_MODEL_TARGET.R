#' @title Publicar o Target e a Divisão da Amostra
#'
#' @usage
#' Publish_ML_MODEL_TARGET(
#'   modelRegistry,
#'   featureGeneration,
#'   splitSet,
#'   dataReferencia
#' )
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Grava em `im.ML_MODEL_TARGET` o TARGET de cada cliente da modelagem, a data do
#' evento (`EVENT_DATE`) e o papel do registro na divisão da amostra
#' (`RESAMPLE_SPLIT`), a partir da tabela `im.SPLIT_SET`.
#'
#' @details
#' A gravação é feita inteiramente em SQL, sem trazer linhas ao R:
#'
#' | Coluna de destino | Origem em `im.SPLIT_SET` |
#' |---|---|
#' | `ID_ML_MODEL_REGISTRY` | `modelRegistry` (provisório) |
#' | `ID_ML_FEATURE_GENERATION` | `featureGeneration` |
#' | `DATA_REFERENCIA` | `dataReferencia`, no primeiro dia do mês |
#' | `SEQUENCIA_CLIENTE` | `SEQUENCIA_CLIENTE` |
#' | `EVENT_DATE` | `EVENT_DATE` (gerada por `Generate_TARGET()`) |
#' | `RESAMPLE_SPLIT` | `SPLIT_ROLE`: `TRAIN`, `VALID` ou `TEST` |
#' | `RESAMPLE_WEIGHT` | `1.0` |
#' | `TARGET_VALUE` | `TARGET` (0 ou 1) |
#' | `TARGET_CLASS` | `Sim` quando `TARGET = 1`, `Nao` caso contrário |
#'
#' `EVENT_DATE` registra o primeiro mês do evento, entre `DATA_TARGET_START` e
#' `DATA_TARGET_LIMIT`, para os positivos, e a própria `DATA_REFERENCIA` para os
#' negativos.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(Publish_ML_MODEL_TARGET, prefix = "##", code = FALSE,
#'   narrow = TRUE), "Publish_ML_MODEL_TARGET_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(Publish_ML_MODEL_TARGET, max_depth = 2,
#'   show_imports = "packages", lines = FALSE), "Publish_ML_MODEL_TARGET_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto e revista na versão 0.2.0 (gravação em
#' SQL a partir de `im.SPLIT_SET`, com `EVENT_DATE`), em estágio homologado.
#'
#' @section Efeitos Colaterais:
#' - substitui em `im.ML_MODEL_TARGET` as linhas do modelo.
#'
#' @param modelRegistry Inteiro com o identificador provisório do modelo.
#' @param featureGeneration Inteiro com `ID_ML_FEATURE_GENERATION` da geração de treino.
#' @param splitSet Nome da tabela de `im` devolvido por `ResampleDataModel()`.
#' @param dataReferencia Data de referência da execução.
#'
#' @returns Inteiro, invisível, com o número de linhas gravadas.
#'
#' @family Publicação do Modelo
#'
#' @seealso \code{\link{ResampleDataModel}}, \code{\link{Generate_TARGET}},
#'   \code{\link{AssignIdentifiers_ML_IM}}
#'
#' @references
#' Kuhn, M., & Johnson, K. (2013). Applied Predictive Modeling. Springer.
#' \url{https://doi.org/10.1007/978-1-4614-6849-3}
#'
#' @examples
#' \dontrun{
#' Publish_ML_MODEL_TARGET(
#'   modelRegistry = 0L,
#'   featureGeneration = -202607L,
#'   splitSet = "SPLIT_SET",
#'   dataReferencia = as.Date("2026-10-01")
#' )
#' }
#'
#' @importFrom DBI dbExecute
#' @importFrom glue glue
#'
#' @export
Publish_ML_MODEL_TARGET <- function(
    modelRegistry,
    featureGeneration,
    splitSet,
    dataReferencia
){
  ## Limpeza do modelo em im
  # Remove linhas anteriores do mesmo modelo
  DBI::dbExecute(
    conn = DuckdbConnection(),
    statement = DuckdbBindParams("DELETE FROM im.ML_MODEL_TARGET WHERE ID_ML_MODEL_REGISTRY = ?", list(as.integer(modelRegistry)))
  )

  ## Gravacao
  # Target, data do evento e papel na divisao da amostra
  qtdRegistros <- DBI::dbExecute(
    conn = DuckdbConnection(),
    statement = DuckdbBindParams(glue::glue("
      INSERT INTO im.ML_MODEL_TARGET
        (ID_ML_MODEL_REGISTRY, ID_ML_FEATURE_GENERATION, DATA_REFERENCIA, SEQUENCIA_CLIENTE,
         EVENT_DATE, RESAMPLE_SPLIT, RESAMPLE_WEIGHT, TARGET_VALUE, TARGET_CLASS)
      SELECT
        ? AS ID_ML_MODEL_REGISTRY,
        ? AS ID_ML_FEATURE_GENERATION,
        CAST(date_trunc('month', CAST(? AS DATE)) AS DATE) AS DATA_REFERENCIA,
        SEQUENCIA_CLIENTE,
        EVENT_DATE,
        SPLIT_ROLE AS RESAMPLE_SPLIT,
        1.0 AS RESAMPLE_WEIGHT,
        TARGET AS TARGET_VALUE,
        CASE WHEN TARGET = 1 THEN 'Sim' ELSE 'Nao' END AS TARGET_CLASS
      FROM im.{splitSet}
    "), list(as.integer(modelRegistry), as.integer(featureGeneration), as.Date(dataReferencia)))
  )

  ## Retorno
  # Retorna o numero de registros
  return(invisible(qtdRegistros))
}
####
## Fim
#
