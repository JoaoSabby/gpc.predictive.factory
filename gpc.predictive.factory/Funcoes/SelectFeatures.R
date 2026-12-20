#' @title Selecionar Features por Filtros e Fixar a Projeção do Modelo
#'
#' @usage
#' SelectFeatures(
#'   splitSet,
#'   thresholdFrequency = GetOption("predy_features_modal_frequency_threshold"),
#'   thresholdCorrelation = GetOption("predy_features_correlation_threshold"),
#'   colunasChave = c("SEQUENCIA_CLIENTE", "TARGET", "EVENT_DATE", "SPLIT_ROLE", "FOLD_ID")
#' )
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Aplica a feature selection por filtros sobre a porção não holdout de `im.SPLIT_SET`
#' e devolve o artefato `SELECT_FEATURES_FILTER`: as features numéricas e as
#' categorias mantidas, os filtros aplicados e a projeção SQL que gera a matriz do
#' modelo, usada no tuning, no ajuste, na avaliação e na predição.
#'
#' @details
#' Cada categoria de uma feature categórica é tratada como uma coluna indicadora
#' (one-hot) \eqn{\mathbb{1}[x = v]}. Para uma coluna \eqn{z} com frequência relativa
#' da moda \eqn{f(z)} na porção de treino:
#'
#' | Ordem | Filtro | `ML_LIBRARY_METHOD` | Critério de remoção | Execução |
#' |---|---|---|---|---|
#' | 1 | zero variance | 8 | um único valor (\eqn{f(z) = 1}) | SQL (`UNPIVOT`) |
#' | 2 | near-zero variance | 9 | \eqn{f(z) \ge} `thresholdFrequency` | SQL (`UNPIVOT`) |
#' | 3 | correlação | 10 | \eqn{|\rho(z_i, z_j)| \ge} `thresholdCorrelation` | R (`sbyops`) |
#'
#' Para uma indicadora com proporção \eqn{p} de uns, \eqn{f = \max(p, 1 - p)}.
#'
#' Os dois primeiros filtros são calculados no DuckDB, com `UNPIVOT` das colunas e
#' contagem por valor, sem trazer dados ao R. Apenas as colunas sobreviventes são
#' projetadas e lidas por Arrow para o filtro de correlação
#' (`sbyops::sby_select_correlation()`).
#'
#' A projeção SQL (`projection_sql`) contém, na ordem da matriz do modelo, as features
#' numéricas e uma expressão `CASE WHEN <feature> = '<categoria>' THEN 1 ELSE 0 END`
#' por categoria mantida, com alias `<FEATURE>_<CATEGORIA>`.
#'
#' ::: {.callout-note}
#' **Estimativa levemente otimista no tuning:** os filtros são aplicados uma única vez
#' sobre toda a porção não holdout, e não dentro de cada fold. As métricas dos folds
#' podem, por isso, ser ligeiramente otimistas; o holdout (`TEST`) não participa da
#' seleção e mantém a avaliação final isenta.
#' :::
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(SelectFeatures, prefix = "##", code = FALSE,
#'   narrow = TRUE), "SelectFeatures_fluxo")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto e revista na versão 0.2.0 (filtros de
#' variância em SQL, categorias fixadas no treino e projeção SQL como artefato), em
#' estágio homologado.
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(SelectFeatures, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "SelectFeatures_dependencias")`
#'
#' @param splitSet Nome da tabela em `im` devolvido por `ResampleDataModel()`.
#' @param thresholdFrequency Limiar da frequência relativa da moda (padrão: opção
#'   `predy_features_modal_frequency_threshold`).
#' @param thresholdCorrelation Limiar da correlação absoluta (padrão: opção
#'   `predy_features_correlation_threshold`).
#' @param colunasChave Colunas que não são features.
#'
#' @returns Lista no formato do payload de `SELECT_FEATURES_FILTER`:
#'   `numeric_features`, `categorical_features`, `filters`, `projection_sql` e
#'   `feature_count`.
#'
#' @family Modelagem
#'
#' @seealso \code{\link{FetchModelMatrix}}, \code{\link{PredictModelData}},
#'   \code{\link{Publish_ML_MODEL_ARTIFACT}}
#'
#' @references
#' Kuhn, M., & Johnson, K. (2013). Applied Predictive Modeling. Springer.
#' \url{https://doi.org/10.1007/978-1-4614-6849-3}
#'
#' Guyon, I., & Elisseeff, A. (2003). An Introduction to Variable and Feature
#' Selection. Journal of Machine Learning Research, 3, 1157-1182.
#' \url{https://www.jmlr.org/papers/v3/guyon03a.html}
#'
#' @examples
#' \dontrun{
#' selectFeaturesFilter <- SelectFeatures(splitSet = "SPLIT_SET")
#' }
#'
#' @importFrom cli cli_alert_info
#' @importFrom DBI dbGetQuery dbQuoteIdentifier dbQuoteString
#' @importFrom glue glue
#' @importFrom sbyops sby_config sby_select_correlation
#' @importFrom tidyselect everything
#'
#' @export
SelectFeatures <- function(
    splitSet,
    thresholdFrequency = GetOption("predy_features_modal_frequency_threshold"),
    thresholdCorrelation = GetOption("predy_features_correlation_threshold"),
    colunasChave = c("SEQUENCIA_CLIENTE", "TARGET", "EVENT_DATE", "SPLIT_ROLE", "FOLD_ID")
){
  ## Colunas candidatas
  # Tipos das colunas de im.SPLIT_SET
  colunas <- DBI::dbGetQuery(
    conn = DuckdbConnection(),
    statement = DuckdbBindParams("
      SELECT column_name, data_type FROM duckdb_columns()
      WHERE database_name = 'im' AND table_name = ?
      ORDER BY column_index
    ", list(splitSet))
  )
  # Exclui as colunas-chave e as datas, que nao sao candidatas a feature
  colunas <- colunas[!(colunas$column_name %in% colunasChave) & toupper(colunas$data_type) != "DATE", ]
  # Texto e listas de valores (ENUM) viram indicadoras por categoria
  colunasTexto <- colunas$column_name[toupper(colunas$data_type) == "VARCHAR" | startsWith(toupper(colunas$data_type), "ENUM")]
  colunasNumericas <- setdiff(colunas$column_name, colunasTexto)
  sqlNumericas <- as.character(DBI::dbQuoteIdentifier(DuckdbConnection(), colunasNumericas))
  sqlTexto <- as.character(DBI::dbQuoteIdentifier(DuckdbConnection(), colunasTexto))

  ## Frequencia da moda das features numericas
  # UNPIVOT na porcao de treino (TRAIN e VALID)
  estatNumericas <- DBI::dbGetQuery(
    conn = DuckdbConnection(),
    statement = glue::glue("
      WITH U AS (
        UNPIVOT (
          SELECT {paste0('CAST(', sqlNumericas, ' AS DOUBLE) AS ', sqlNumericas, collapse = ', ')}
          FROM im.{splitSet} WHERE SPLIT_ROLE <> 'TEST'
        ) ON COLUMNS(*) INTO NAME FEATURE VALUE VALOR
      ),
      F AS (SELECT FEATURE, VALOR, count(*) AS N FROM U GROUP BY ALL)
      SELECT FEATURE, count(*) AS N_DISTINCT, max(N) / sum(N) AS MODAL_FREQUENCY
      FROM F GROUP BY FEATURE
    ")
  )
  # Candidatas numericas: expressao e alias iguais ao nome da coluna
  candidatas <- tibble::tibble(
    nome = estatNumericas$FEATURE,
    origem = estatNumericas$FEATURE,
    categoria = NA_character_,
    expressao = as.character(DBI::dbQuoteIdentifier(DuckdbConnection(), estatNumericas$FEATURE)),
    zeroVariance = estatNumericas$N_DISTINCT == 1,
    modalFrequency = as.numeric(estatNumericas$MODAL_FREQUENCY)
  )

  ## Frequencia das categorias das features de texto
  # Cada categoria e uma indicadora com proporcao p; moda = max(p, 1 - p)
  if(length(colunasTexto) > 0L){
    estatTexto <- DBI::dbGetQuery(
      conn = DuckdbConnection(),
      statement = glue::glue("
        WITH U AS (
          UNPIVOT (
            SELECT {paste0('CAST(', sqlTexto, ' AS VARCHAR) AS ', sqlTexto, collapse = ', ')}
            FROM im.{splitSet} WHERE SPLIT_ROLE <> 'TEST'
          ) ON COLUMNS(*) INTO NAME FEATURE VALUE CATEGORIA
        ),
        F AS (SELECT FEATURE, CATEGORIA, count(*) AS N FROM U GROUP BY ALL)
        SELECT FEATURE, CATEGORIA, N / sum(N) OVER (PARTITION BY FEATURE) AS P
        FROM F
      ")
    )
    # Alias da indicadora: FEATURE_CATEGORIA com caracteres nao alfanumericos trocados por _
    nomeIndicadora <- paste0(estatTexto$FEATURE, "_", gsub("[^A-Za-z0-9]+", "_", estatTexto$CATEGORIA))
    candidatas <- rbind(
      candidatas,
      tibble::tibble(
        nome = nomeIndicadora,
        origem = estatTexto$FEATURE,
        categoria = estatTexto$CATEGORIA,
        expressao = paste0(
          "CASE WHEN ", DBI::dbQuoteIdentifier(DuckdbConnection(), estatTexto$FEATURE),
          " = ", DBI::dbQuoteString(DuckdbConnection(), estatTexto$CATEGORIA), " THEN 1 ELSE 0 END"
        ),
        zeroVariance = estatTexto$P >= 1,
        modalFrequency = pmax(estatTexto$P, 1 - estatTexto$P)
      )
    )
  }

  ## Filtros de variancia
  # Zero variance e near-zero variance
  removidasZero <- candidatas$nome[candidatas$zeroVariance]
  removidasQuaseZero <- candidatas$nome[!candidatas$zeroVariance & candidatas$modalFrequency >= thresholdFrequency]
  candidatas <- candidatas[!(candidatas$nome %in% c(removidasZero, removidasQuaseZero)), ]
  candidatas <- candidatas[order(!is.na(candidatas$categoria), candidatas$nome), ]

  ## Filtro de correlacao
  # Projeta as sobreviventes na porcao de treino e le por Arrow
  projecaoCandidatas <- paste0(
    candidatas$expressao, " AS ", DBI::dbQuoteIdentifier(DuckdbConnection(), candidatas$nome),
    collapse = ",\n  "
  )
  # Matriz de treino (TRAIN e VALID) com as candidatas remanescentes, para a correlacao
  dadosTreino <- FetchModelMatrix(
    tabela = splitSet,
    projectionSql = projecaoCandidatas,
    condicao = "SPLIT_ROLE <> 'TEST'"
  )
  # Correlacao absoluta entre as colunas da matriz
  sbyops::sby_config(sby_config_max_threads = min(12L, GetOption("predy_threads_limit")))
  mantidas <- colnames(sbyops::sby_select_correlation(
    .data = dadosTreino$features,
    tidyselect::everything(),
    threshold = thresholdCorrelation
  ))
  # Registra as removidas por correlacao e mantem as selecionadas
  removidasCorrelacao <- setdiff(candidatas$nome, mantidas)
  candidatas <- candidatas[candidatas$nome %in% mantidas, ]

  ## Artefato SELECT_FEATURES_FILTER
  # Features numericas, categorias por feature, filtros e projecao
  numericas <- candidatas$nome[is.na(candidatas$categoria)]
  categoricas <- candidatas[!is.na(candidatas$categoria), ]
  selectFeaturesFilter <- list(
    numeric_features = I(numericas),
    categorical_features = lapply(split(categoricas$categoria, categoricas$origem), I),
    filters = list(
      list(id_ml_library_method = 8L, method_name = "ZERO_VARIANCE_FILTER", threshold = NA, removed = I(removidasZero)),
      list(id_ml_library_method = 9L, method_name = "NEAR_ZERO_VARIANCE_FILTER", threshold = thresholdFrequency, removed = I(removidasQuaseZero)),
      list(id_ml_library_method = 10L, method_name = "CORRELATION_FILTER", threshold = thresholdCorrelation, removed = I(removidasCorrelacao))
    ),
    projection_sql = paste0(
      candidatas$expressao, " AS ", DBI::dbQuoteIdentifier(DuckdbConnection(), candidatas$nome),
      collapse = ",\n  "
    ),
    feature_count = nrow(candidatas)
  )
  # Resumo no console
  cli::cli_alert_info("{nrow(candidatas)} coluna{?s} mantida{?s} na matriz do modelo")

  ## Retorno
  # Retorna o artefato
  return(selectFeaturesFilter)
}
####
## Fim
#
