#' @title Consolidar Target e Features em Dados Históricos
#'
#' @usage
#' ConsolidateHistoricalData(table_TARGET, featureStore, featureGeneration)
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Une o target da learning task, gerado no Oracle Database, à feature store de treino,
#' carregada no DuckDB em memória, e grava o resultado em `im.HISTORICAL_DATA`.
#'
#' @details
#' `historicalData` é o segundo dos três estados das features: está no nível da
#' learning task e contém o TARGET e a data do evento. A união é um `INNER JOIN` por
#' `SEQUENCIA_CLIENTE`; clientes sem target ou sem features são descartados.
#'
#' ```sql
#' CREATE OR REPLACE TEMPORARY TABLE HISTORICAL_DATA_LOCAL AS
#' SELECT f.SEQUENCIA_CLIENTE, CAST(t.TARGET AS INTEGER) AS TARGET, t.EVENT_DATE,
#'        f.* EXCLUDE (ID_ML_FEATURE_GENERATION, DATA_REFERENCIA, SEQUENCIA_CLIENTE)
#' FROM im.ML_FEATURE_STORE f
#' JOIN ora_bulk.<table_TARGET> t ON t.SEQUENCIA_CLIENTE = f.SEQUENCIA_CLIENTE
#' WHERE f.ID_ML_FEATURE_GENERATION = <featureGeneration>
#'
#' CREATE OR REPLACE TABLE im.HISTORICAL_DATA AS
#' SELECT * FROM temp.HISTORICAL_DATA_LOCAL
#' ```
#'
#' A união é gravada primeiro numa tabela temporária local ao processo
#' (`temp.HISTORICAL_DATA_LOCAL`) e só então copiada para `im`: o cliente Quack não aceita,
#' numa mesma instrução, gravar em `im` lendo de `im` e do Oracle ao mesmo tempo (erro
#' "Multiple streaming scans or streaming scans + CTAS / insert in the same query"). A
#' tabela temporária é removida ao final, com ou sem erro.
#'
#' O target é lido pelo catálogo `ora_bulk` (extensão `oraduck`). `TARGET` é inteiro (1
#' para o evento, 0 caso contrário); a conversão para as classes `Sim` e `Nao` ocorre
#' apenas na publicação (`Publish_ML_MODEL_TARGET()`) e nas métricas.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(ConsolidateHistoricalData, prefix = "##", code = FALSE,
#'   narrow = TRUE), "ConsolidateHistoricalData_fluxo")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto e revista na versão 0.2.0 (consolidação
#' em SQL no DuckDB, com `EVENT_DATE`), em estágio homologado.
#'
#' @section Efeitos Colaterais:
#' - recria a tabela `im.HISTORICAL_DATA`;
#' - cria e remove a tabela temporária local `temp.HISTORICAL_DATA_LOCAL`.
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(ConsolidateHistoricalData, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "ConsolidateHistoricalData_dependencias")`
#'
#' @param table_TARGET Nome da tabela do target no Oracle, devolvido por
#'   `Generate_TARGET()`, com `SEQUENCIA_CLIENTE`, `TARGET` e `EVENT_DATE`.
#' @param featureStore Resultado do node `featureStoreTreino`. Não é usado no corpo da
#'   função: estabelece a dependência no grafo do `targets`.
#' @param featureGeneration Inteiro com `ID_ML_FEATURE_GENERATION` da geração de treino.
#'
#' @returns Vetor de caracteres `"HISTORICAL_DATA"`, nome da tabela em `im`.
#'
#' @family Modelagem
#'
#' @seealso \code{\link{Generate_TARGET}}, \code{\link{Publish_ML_FEATURE_STORE}},
#'   \code{\link{PreprocessFeatures}}
#'
#' @references
#' Brito, J. B. G. et al. (2024). A framework to improve churn prediction performance
#' in retail banking. Financial Innovation, 10, 17.
#' \url{https://doi.org/10.1186/s40854-023-00558-3}
#'
#' @examples
#' \dontrun{
#' ConsolidateHistoricalData(
#'   table_TARGET = "IM_ML_TARGET_OF_INFLOW_AUTHORISED",
#'   featureStore = featureStoreTreino,
#'   featureGeneration = -202607L
#' )
#' }
#'
#' @importFrom DBI dbExecute
#' @importFrom glue glue
#'
#' @export
ConsolidateHistoricalData <- function(table_TARGET, featureStore, featureGeneration){
  ## Uniao do target com a feature store
  # O cliente Quack nao grava em im uma consulta que combina a leitura de im com a
  # leitura do Oracle; a uniao e feita numa tabela temporaria local ao processo
  DBI::dbExecute(
    conn = DuckdbConnection(),
    statement = glue::glue("
      CREATE OR REPLACE TEMPORARY TABLE HISTORICAL_DATA_LOCAL AS
      SELECT
        f.SEQUENCIA_CLIENTE,
        CAST(t.TARGET AS INTEGER) AS TARGET,
        CAST(t.EVENT_DATE AS DATE) AS EVENT_DATE,
        f.* EXCLUDE (ID_ML_FEATURE_GENERATION, DATA_REFERENCIA, SEQUENCIA_CLIENTE)
      FROM im.ML_FEATURE_STORE f
      JOIN ora_bulk.{table_TARGET} t ON t.SEQUENCIA_CLIENTE = f.SEQUENCIA_CLIENTE
      WHERE f.ID_ML_FEATURE_GENERATION = {as.integer(featureGeneration)}
    ")
  )
  # Remove a tabela temporaria ao final, com ou sem erro
  on.exit(
    DBI::dbExecute(conn = DuckdbConnection(), statement = "DROP TABLE IF EXISTS temp.HISTORICAL_DATA_LOCAL"),
    add = TRUE
  )

  ## Gravacao em im
  # Grava os dados historicos em im a partir da tabela temporaria
  DBI::dbExecute(
    conn = DuckdbConnection(),
    statement = "CREATE OR REPLACE TABLE im.HISTORICAL_DATA AS SELECT * FROM temp.HISTORICAL_DATA_LOCAL"
  )

  ## Retorno
  # Retorna o nome da tabela em im
  return("HISTORICAL_DATA")
}
####
## Fim
#
