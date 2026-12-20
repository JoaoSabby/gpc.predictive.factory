#' @title Publicar a Feature Store da Geração no DuckDB em Memória
#'
#' @usage
#' Publish_ML_FEATURE_STORE(
#'   table_FEATURE_STORE,
#'   featureGeneration,
#'   featureGenerationProcessed
#' )
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Carrega em `im.ML_FEATURE_STORE` a feature store da geração: a partir da tabela
#' In-Memory do Oracle Database gerada na execução, quando o contexto é novo, ou a
#' partir do DuckDB nativo (`dk`), quando o contexto já foi publicado.
#'
#' @details
#' A feature store é o primeiro dos três estados das features: está no nível do
#' contexto (data de referência, summary window e landmark window) e não contém o
#' TARGET. As etapas seguintes (`ConsolidateHistoricalData()` e
#' `PredictModelData()`) leem as features de `im.ML_FEATURE_STORE`.
#'
#' | `featureGenerationProcessed` | Origem | Identificador gravado |
#' |---|---|---|
#' | `FALSE` | `ora_bulk.IM_ML_FEATURE_STORE_<SUFIXO>` (Oracle, via `oraduck`) | provisório |
#' | `TRUE` | `dk.ML_FEATURE_STORE` | definitivo |
#'
#' No caso de contexto novo, as colunas de `ML_FEATURE_STORE` são associadas por nome
#' às colunas da tabela do Oracle: `ID_ML_FEATURE_GENERATION` recebe o identificador
#' provisório, `DATA_REFERENCIA` é derivada de `DATA_REFERENCIA_FEATURE` e as colunas
#' sem origem recebem `NULL`, com aviso. A tabela `IM_ML_FEATURE_STORE_<SUFIXO>` do
#' Oracle é uma tabela In-Memory (`INMEMORY`) do schema, distinta do catálogo `im` do
#' DuckDB.
#'
#' Os tipos do DuckDB são mais restritos que os do Oracle, e a conversão é explícita:
#'
#' | Tipo em `im.ML_FEATURE_STORE` | Conversão |
#' |---|---|
#' | `BOOLEAN` | 0 e 1 viram `FALSE` e `TRUE`; outro valor interrompe a carga |
#' | `ENUM` de códigos numéricos | o valor passa por inteiro, o que remove zeros à esquerda |
#' | `ENUM` de textos | conversão direta; valor fora da lista interrompe a carga |
#' | inteiros sem sinal | conversão implícita; valor negativo interrompe a carga |
#'
#' A leitura usa o catálogo `ora_bulk` (extensão `oraduck`), que transfere o resultado em
#' lotes de Arrow, adequado ao volume da feature store.
#'
#' Depois da carga de um contexto novo, a função confere que cada `SEQUENCIA_CLIENTE`
#' aparece uma única vez e interrompe com erro se houver repetição. Uma lineage com mais
#' de uma linha por cliente duplica clientes no `left_join()` da feature store, e a chave
#' primária do Oracle só recusaria essas linhas no deploy, depois do treino.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(Publish_ML_FEATURE_STORE, prefix = "##", code = FALSE,
#'   narrow = TRUE), "Publish_ML_FEATURE_STORE_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(Publish_ML_FEATURE_STORE, max_depth = 2,
#'   show_imports = "packages", lines = FALSE), "Publish_ML_FEATURE_STORE_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto e revista na versão 0.2.0 (carga em
#' `im` e reaproveitamento do contexto), em estágio homologado.
#'
#' @section Efeitos Colaterais:
#' - substitui em `im.ML_FEATURE_STORE` as linhas da geração.
#'
#' @param table_FEATURE_STORE Nome da tabela In-Memory do Oracle devolvido por
#'   `Generate_IM_ML_FEATURE_STORE()` (ex.: `"IM_ML_FEATURE_STORE_TREINO"`).
#' @param featureGeneration Inteiro com `ID_ML_FEATURE_GENERATION` devolvido por
#'   `Publish_ML_FEATURE_GENERATION()`.
#' @param featureGenerationProcessed Lógico devolvido por
#'   `CheckFeatureGenerationExists()`.
#'
#' @returns Inteiro, invisível, com o número de linhas carregadas.
#'
#' @family Publicação do Modelo
#'
#' @seealso \code{\link{Generate_IM_ML_FEATURE_STORE}},
#'   \code{\link{ConsolidateHistoricalData}}, \code{\link{PredictModelData}}
#'
#' @references
#' DuckDB. Enum Data Type.
#' \url{https://duckdb.org/docs/stable/sql/data_types/enum}
#'
#' Apache Arrow. Columnar Format Specification.
#' \url{https://arrow.apache.org/docs/format/Columnar.html}
#'
#' @examples
#' \dontrun{
#' Publish_ML_FEATURE_STORE(
#'   table_FEATURE_STORE = "IM_ML_FEATURE_STORE_TREINO",
#'   featureGeneration = -202607L,
#'   featureGenerationProcessed = FALSE
#' )
#' }
#'
#' @importFrom cli cli_alert_warning
#' @importFrom DBI dbExecute dbGetQuery dbQuoteIdentifier
#' @importFrom glue glue
#'
#' @export
Publish_ML_FEATURE_STORE <- function(
    table_FEATURE_STORE,
    featureGeneration,
    featureGenerationProcessed
){
  ## Limpeza da geracao em im
  # Remove linhas anteriores da mesma geracao
  DBI::dbExecute(
    conn = DuckdbConnection(),
    statement = DuckdbBindParams("DELETE FROM im.ML_FEATURE_STORE WHERE ID_ML_FEATURE_GENERATION = ?", list(as.integer(featureGeneration)))
  )

  ## Contexto ja publicado
  # Copia a feature store do DuckDB nativo
  if(isTRUE(featureGenerationProcessed)){
    qtdRegistros <- DBI::dbExecute(
      conn = DuckdbConnection(),
      statement = DuckdbBindParams("
        INSERT INTO im.ML_FEATURE_STORE BY NAME
        SELECT * FROM dk.ML_FEATURE_STORE WHERE ID_ML_FEATURE_GENERATION = ?
      ", list(as.integer(featureGeneration)))
    )
    return(invisible(qtdRegistros))
  }

  ## Colunas de origem e destino
  # Colunas e tipos da tabela de destino
  destino <- DBI::dbGetQuery(
    conn = DuckdbConnection(),
    statement = "
      SELECT column_name, data_type FROM duckdb_columns()
      WHERE database_name = 'im' AND table_name = 'ML_FEATURE_STORE'
      ORDER BY column_index
    "
  )
  # Nomes e tipos das colunas de destino, na ordem da tabela
  colunasDestino <- destino$column_name
  tiposDestino <- destino$data_type
  # Colunas da feature store In-Memory do Oracle
  colunasOrigem <- colnames(DBI::dbGetQuery(
    conn = DuckdbConnection(),
    statement = glue::glue("SELECT * FROM ora_bulk.{table_FEATURE_STORE} LIMIT 0")
  ))

  ## Lista de selecao
  # Coluna de mesmo nome ou nulo quando nao ha origem
  colunasSql <- as.character(DBI::dbQuoteIdentifier(DuckdbConnection(), colunasDestino))
  selecao <- ifelse(
    test = colunasDestino %in% colunasOrigem,
    yes = colunasSql,
    no = paste0("NULL AS ", colunasSql)
  )
  # Indicadores: o Oracle grava 0 ou 1; outro valor interrompe a carga, como o CHECK
  logico <- colunasDestino %in% colunasOrigem & tiposDestino == "BOOLEAN"
  selecao[logico] <- paste0(
    "CASE WHEN ", colunasSql[logico], " IS NULL THEN NULL",
    " WHEN ", colunasSql[logico], " IN (0, 1) THEN ", colunasSql[logico], " = 1",
    " ELSE error('Valor fora de (0, 1) em ", colunasDestino[logico], "') END AS ", colunasSql[logico]
  )
  # Listas de valores (ENUM): codigos numericos passam por inteiro, o que remove zeros
  # a esquerda do texto da lineage; valor fora da lista interrompe a carga
  lista <- colunasDestino %in% colunasOrigem & startsWith(tiposDestino, "ENUM")
  codigo <- lista & grepl("^ENUM\\(('[0-9]+'(, )?)+\\)$", tiposDestino)
  selecao[lista] <- ifelse(
    test = codigo[lista],
    yes = paste0("CAST(CAST(CAST(", colunasSql[lista], " AS BIGINT) AS VARCHAR) AS ", tiposDestino[lista], ") AS ", colunasSql[lista]),
    no = paste0("CAST(", colunasSql[lista], " AS ", tiposDestino[lista], ") AS ", colunasSql[lista])
  )
  # Identificador provisorio e data de referencia
  selecao[colunasDestino == "ID_ML_FEATURE_GENERATION"] <- glue::glue(
    "{as.integer(featureGeneration)} AS ID_ML_FEATURE_GENERATION"
  )
  # DATA_REFERENCIA: primeiro dia do mes da data das features
  selecao[colunasDestino == "DATA_REFERENCIA"] <-
    "CAST(date_trunc('month', CAST(DATA_REFERENCIA_FEATURE AS DATE)) AS DATE) AS DATA_REFERENCIA"
  # Informa as colunas sem origem
  semOrigem <- setdiff(colunasDestino, c(colunasOrigem, "ID_ML_FEATURE_GENERATION", "DATA_REFERENCIA"))
  if(length(semOrigem) > 0L){
    cli::cli_alert_warning("Colunas de ML_FEATURE_STORE sem origem em {table_FEATURE_STORE}: {.val {semOrigem}}")
  }

  ## Gravacao
  # Carrega a feature store do Oracle em im
  qtdRegistros <- DBI::dbExecute(
    conn = DuckdbConnection(),
    statement = glue::glue("
      INSERT INTO im.ML_FEATURE_STORE ({paste(colunasSql, collapse = ', ')})
      SELECT {paste(selecao, collapse = ', ')}
      FROM ora_bulk.{table_FEATURE_STORE}
    ")
  )

  ## Unicidade do cliente
  # Uma lineage com mais de uma linha por cliente duplica clientes no left_join da
  # feature store; o Oracle so recusaria no deploy, depois do treino
  qtdDuplicados <- DBI::dbGetQuery(
    conn = DuckdbConnection(),
    statement = DuckdbBindParams("
      SELECT COUNT(*) - COUNT(DISTINCT SEQUENCIA_CLIENTE) AS N
      FROM im.ML_FEATURE_STORE
      WHERE ID_ML_FEATURE_GENERATION = ?
    ", list(as.integer(featureGeneration)))
  )$N

  # Interrompe antes do treino quando ha cliente repetido
  if(qtdDuplicados > 0L){
    cli::cli_abort(
      "{table_FEATURE_STORE} tem {qtdDuplicados} linha(s) repetida(s) de SEQUENCIA_CLIENTE."
    )
  }

  ## Retorno
  # Retorna o numero de registros
  return(invisible(qtdRegistros))
}
####
## Fim
#
