#' @title Publicar o Relatório de Conformidade da Feature Store com o Pointblank
#'
#' @usage
#' PublishPointblankAgent(
#'   featureGenerationTreino,
#'   featureGenerationPredicao,
#'   featureStoreTreino,
#'   featureStorePredicao,
#'   modelRunConfig
#' )
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Aplica, com um agent do pointblank, as regras do DDL de `ML_FEATURE_STORE` às gerações
#' de treino e de predição do modelo em `im.ML_FEATURE_STORE` e grava o relatório em HTML
#' (artefato `POINTBLANK_VALID_I`, fluxo Data Quality Reporting do pointblank).
#'
#' @details
#' As regras vêm de `Sources/feature_store_rules.yaml`, gerado do DDL DuckDB de
#' `ML_FEATURE_STORE` por `scripts/features-catalogo.R`. Para cada coluna:
#'
#' | No DDL | Passo do agent |
#' |---|---|
#' | tipo `INTEGER`, `UTINYINT`, `USMALLINT` | `col_is_integer()` |
#' | tipo `UINTEGER`, `DECIMAL` | `col_is_numeric()` |
#' | tipo `BOOLEAN` | `col_is_logical()` |
#' | tipo `ENUM` | `col_is_factor()` |
#' | tipo `VARCHAR`, `DATE` | `col_is_character()`, `col_is_date()` |
#' | `NOT NULL` | `col_vals_not_null()` |
#' | lista do `ENUM` ou `CHECK (x IN (...))` | `col_vals_in_set()` |
#' | `CHECK (x BETWEEN a AND b)` | `col_vals_between()` |
#' | `CHECK (x >= v)` ou `CHECK (x > v)` | `col_vals_gte()` ou `col_vals_gt()` |
#' | demais `CHECK` | `col_vals_equal()` sobre a coluna `REGRA_CHECK`, calculada por precondição com o SQL da restrição (nulo passa, como no `CHECK`) |
#'
#' Os passos são ordenados por lineage, e o rótulo de cada passo traz a lineage e a
#' coluna. Cada passo é segmentado por `ID_ML_FEATURE_GENERATION`, de modo que o relatório
#' mostra o resultado da geração de treino e o da geração de predição. Os valores ausentes
#' passam nas regras de domínio (`na_pass = TRUE`), como no banco.
#'
#' O agent não interrompe nem alerta o pipeline: o relatório é evidência de conformidade,
#' pois o próprio banco já impõe as restrições. A verificação roda no DuckDB, sem trazer
#' os dados ao R.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(PublishPointblankAgent, prefix = "##", code = FALSE,
#'   narrow = TRUE), "PublishPointblankAgent_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(PublishPointblankAgent, max_depth = 2,
#'   show_imports = "packages", lines = FALSE), "PublishPointblankAgent_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.2.0 do projeto, em estágio homologado.
#'
#' @section Efeitos Colaterais:
#' - grava `POINTBLANK_VALID_I_<idModel>.html` em `modelRunConfig$paths$reportsPath`.
#'
#' @param featureGenerationTreino Identificador da geração de treino, devolvido por
#'   `Publish_ML_FEATURE_GENERATION()`.
#' @param featureGenerationPredicao Identificador da geração de predição, devolvido por
#'   `Publish_ML_FEATURE_GENERATION()`.
#' @param featureStoreTreino Resultado de `Publish_ML_FEATURE_STORE()` da geração de
#'   treino; garante que a feature store está em `im` antes da verificação.
#' @param featureStorePredicao Resultado de `Publish_ML_FEATURE_STORE()` da geração de
#'   predição.
#' @param modelRunConfig Lista de configuração da execução
#'   (`LoadPredictiveModelRunConfig()`).
#'
#' @returns Caminho do arquivo HTML do relatório.
#'
#' @family Publicação do Modelo
#'
#' @seealso \code{\link{PublishPointblankInformant}},
#'   \code{\link{Publish_ML_FEATURE_STORE}}, \code{\link{Publish_ML_MODEL_ARTIFACT}}
#'
#' @references
#' Iannone, R. pointblank: Data Validation and Organization of Metadata for
#' Local and Remote Tables. \url{https://rstudio.github.io/pointblank/}
#'
#' Pointblank. Introduction to the Data Quality Reporting Workflow (VALID-I).
#' \url{https://rstudio.github.io/pointblank/articles/VALID-I.html}
#'
#' @examples
#' \dontrun{
#' arquivoAgent <- PublishPointblankAgent(
#'   featureGenerationTreino, featureGenerationPredicao,
#'   featureStoreTreino, featureStorePredicao, modelRunConfig
#' )
#' }
#'
#' @importFrom pointblank create_agent interrogate export_report col_is_integer
#'   col_is_numeric col_is_logical col_is_factor col_is_character col_is_date
#'   col_vals_not_null col_vals_in_set col_vals_between col_vals_gte col_vals_gt
#'   col_vals_equal vars
#' @importFrom dplyr tbl sql mutate
#' @importFrom rlang expr new_function pairlist2
#' @importFrom yaml read_yaml
#' @importFrom glue glue
#'
#' @export
PublishPointblankAgent <- function(
    featureGenerationTreino,
    featureGenerationPredicao,
    featureStoreTreino,
    featureStorePredicao,
    modelRunConfig
){
  ## Regras e textos
  # Regras derivadas do DDL, ordenadas por lineage, e textos gerais
  pastaSources <- file.path(Sys.getenv("DirProjetos"), "gpc.predictive.factory", "Sources")
  regras <- yaml::read_yaml(file.path(pastaSources, "feature_store_rules.yaml"))
  regras <- regras[order(vapply(regras, `[[`, character(1L), "lineage"), vapply(regras, `[[`, character(1L), "column"))]
  textos <- yaml::read_yaml(file.path(pastaSources, "pointblank_info.yaml"))

  ## Tabela verificada
  # Geracoes de treino e de predicao do modelo em im.ML_FEATURE_STORE
  geracoes <- unique(as.integer(c(featureGenerationTreino, featureGenerationPredicao)))
  tabela <- dplyr::tbl(
    src = DuckdbConnection(),
    from = dplyr::sql(glue::glue(
      "SELECT * FROM im.ML_FEATURE_STORE WHERE ID_ML_FEATURE_GENERATION IN ({paste(geracoes, collapse = ', ')})"
    ))
  )

  ## Agent
  # Rotulo com o modelo e o texto geral
  agent <- pointblank::create_agent(
    tbl = tabela,
    tbl_name = "ML_FEATURE_STORE",
    label = glue::glue("Predictive Factory · {modelRunConfig$idModel} · {textos$agent_label}"),
    lang = "pt",
    locale = "pt_BR"
  )

  ## Passos
  # Um conjunto de passos por coluna: tipo, obrigatoriedade e restricao CHECK
  segmento <- pointblank::vars(ID_ML_FEATURE_GENERATION)
  agent <- Reduce(
    f = function(agenteAtual, regra){
      rotulo <- paste0(regra$lineage, " · ", regra$column)
      coluna <- regra$column
      # Tipo de dado declarado no DDL
      # (classe da coluna no R: UINTEGER chega como double e ENUM como fator)
      agenteAtual <- switch(
        sub("\\(.*$", "", regra$data_type),
        INTEGER = ,
        UTINYINT = ,
        USMALLINT = pointblank::col_is_integer(agenteAtual, columns = coluna, label = rotulo),
        UINTEGER = ,
        DECIMAL = pointblank::col_is_numeric(agenteAtual, columns = coluna, label = rotulo),
        BOOLEAN = pointblank::col_is_logical(agenteAtual, columns = coluna, label = rotulo),
        ENUM = pointblank::col_is_factor(agenteAtual, columns = coluna, label = rotulo),
        VARCHAR = pointblank::col_is_character(agenteAtual, columns = coluna, label = rotulo),
        DATE = pointblank::col_is_date(agenteAtual, columns = coluna, label = rotulo),
        agenteAtual
      )
      # Coluna obrigatoria
      if(isTRUE(regra$not_null)){
        agenteAtual <- pointblank::col_vals_not_null(
          agenteAtual, columns = coluna, segments = segmento, label = rotulo
        )
      }
      # Restricao CHECK
      if(!is.null(regra$rule)){
        agenteAtual <- switch(
          regra$rule$type,
          in_set = pointblank::col_vals_in_set(
            agenteAtual, columns = coluna, set = c(unlist(regra$rule$set), NA),
            segments = segmento, label = rotulo
          ),
          between = pointblank::col_vals_between(
            agenteAtual, columns = coluna, left = regra$rule$left,
            right = regra$rule$right, na_pass = TRUE, segments = segmento, label = rotulo
          ),
          gte = pointblank::col_vals_gte(
            agenteAtual, columns = coluna, value = regra$rule$value,
            na_pass = TRUE, segments = segmento, label = rotulo
          ),
          gt = pointblank::col_vals_gt(
            agenteAtual, columns = coluna, value = regra$rule$value,
            na_pass = TRUE, segments = segmento, label = rotulo
          ),
          # A expressao do CHECK vira a coluna REGRA_CHECK por precondicao; o
          # col_vals_expr() nao aceita objeto sql e falha em tabelas de banco (dbplyr)
          expr = pointblank::col_vals_equal(
            agenteAtual, columns = "REGRA_CHECK", value = TRUE, na_pass = TRUE,
            preconditions = rlang::new_function(
              args = rlang::pairlist2(x = ),
              body = rlang::expr(dplyr::mutate(x, REGRA_CHECK = dplyr::sql(!!regra$rule$sql))),
              env = globalenv()
            ),
            segments = segmento, label = rotulo
          ),
          agenteAtual
        )
      }
      agenteAtual
    },
    x = regras,
    init = agent
  )

  ## Verificacao e relatorio
  # Executa os passos no DuckDB e grava o relatorio em HTML
  agent <- pointblank::interrogate(agent, extract_failed = FALSE, progress = FALSE)
  arquivoAgent <- file.path(
    modelRunConfig$paths$reportsPath,
    paste0("POINTBLANK_VALID_I_", modelRunConfig$idModel, ".html")
  )
  # Exporta o relatorio de validacao em HTML
  pointblank::export_report(agent, filename = arquivoAgent, quiet = TRUE)

  ## Retorno
  # Caminho do relatorio
  return(arquivoAgent)
}
####
## Fim
#
