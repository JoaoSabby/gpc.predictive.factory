#' @title Publicar o Dicionário da Feature Store com o Pointblank
#'
#' @usage
#' PublishPointblankInformant(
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
#' Monta, com um informant do pointblank, o dicionário das colunas de
#' `ML_FEATURE_STORE` nas gerações de treino e de predição do modelo e grava o relatório
#' em HTML (artefato `POINTBLANK_INFO`).
#'
#' @details
#' Para cada coluna, o relatório traz a descrição, a lineage de origem, o tipo de dado, a
#' obrigatoriedade e a regra de domínio, lidos de `Sources/feature_store_rules.yaml`
#' (gerado do DDL e dos cabeçalhos roxygen das lineages). As seções gerais, com as normas
#' de referência, a origem das regras e as observações, vêm de
#' `Sources/pointblank_info.yaml`.
#'
#' O informant lê da tabela apenas as dimensões (número de linhas e de colunas), em
#' `incorporate()`; nenhum valor de cliente é incluído no relatório.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(PublishPointblankInformant, prefix = "##", code = FALSE,
#'   narrow = TRUE), "PublishPointblankInformant_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(PublishPointblankInformant, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "PublishPointblankInformant_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.2.0 do projeto, em estágio homologado.
#'
#' @section Efeitos Colaterais:
#' - grava `POINTBLANK_INFO_<idModel>.html` em `modelRunConfig$paths$reportsPath`.
#'
#' @param featureGenerationTreino Identificador da geração de treino, devolvido por
#'   `Publish_ML_FEATURE_GENERATION()`.
#' @param featureGenerationPredicao Identificador da geração de predição, devolvido por
#'   `Publish_ML_FEATURE_GENERATION()`.
#' @param featureStoreTreino Resultado de `Publish_ML_FEATURE_STORE()` da geração de
#'   treino; garante que a feature store está em `im`.
#' @param featureStorePredicao Resultado de `Publish_ML_FEATURE_STORE()` da geração de
#'   predição.
#' @param modelRunConfig Lista de configuração da execução
#'   (`LoadPredictiveModelRunConfig()`).
#'
#' @returns Caminho do arquivo HTML do relatório.
#'
#' @family Publicação do Modelo
#'
#' @seealso \code{\link{PublishPointblankAgent}}, \code{\link{Publish_ML_MODEL_ARTIFACT}}
#'
#' @references
#' Iannone, R. pointblank: Data Validation and Organization of Metadata for
#' Local and Remote Tables. \url{https://rstudio.github.io/pointblank/}
#'
#' Pointblank. Intro to Information Management.
#' \url{https://rstudio.github.io/pointblank/articles/INFO-1.html}
#'
#' @examples
#' \dontrun{
#' arquivoInformant <- PublishPointblankInformant(
#'   featureGenerationTreino, featureGenerationPredicao,
#'   featureStoreTreino, featureStorePredicao, modelRunConfig
#' )
#' }
#'
#' @importFrom dplyr sql tbl
#' @importFrom glue glue
#' @importFrom pointblank create_informant export_report incorporate info_columns
#'   info_section info_tabular
#' @importFrom stats setNames
#' @importFrom yaml read_yaml
#'
#' @export
PublishPointblankInformant <- function(
    featureGenerationTreino,
    featureGenerationPredicao,
    featureStoreTreino,
    featureStorePredicao,
    modelRunConfig
){
  ## Regras e textos
  # Colunas com descricao, lineage e regra, e textos gerais
  pastaSources <- file.path(Sys.getenv("DirProjetos"), "gpc.predictive.factory", "Sources")
  regras <- yaml::read_yaml(file.path(pastaSources, "feature_store_rules.yaml"))
  textos <- yaml::read_yaml(file.path(pastaSources, "pointblank_info.yaml"))

  ## Tabela documentada
  # Geracoes de treino e de predicao do modelo em im.ML_FEATURE_STORE
  geracoes <- unique(as.integer(c(featureGenerationTreino, featureGenerationPredicao)))
  tabela <- dplyr::tbl(
    src = DuckdbConnection(),
    from = dplyr::sql(glue::glue(
      "SELECT * FROM im.ML_FEATURE_STORE WHERE ID_ML_FEATURE_GENERATION IN ({paste(geracoes, collapse = ', ')})"
    ))
  )

  ## Informant
  # Descricao geral da tabela
  informant <- pointblank::create_informant(
    tbl = tabela,
    tbl_name = "ML_FEATURE_STORE",
    label = glue::glue("Predictive Factory · {modelRunConfig$idModel} · dicionário da feature store"),
    lang = "pt",
    locale = "pt_BR"
  ) |>
    pointblank::info_tabular(
      descricao = textos$informant_description,
      geracoes = glue::glue("Treino: {featureGenerationTreino}; predição: {featureGenerationPredicao}")
    )

  ## Colunas
  # Descricao, lineage, tipo, obrigatoriedade e regra de cada coluna
  informant <- Reduce(
    f = function(informanteAtual, regra){
      regraTexto <- if(is.null(regra$check_sql)) "sem restrição de domínio" else paste0("`", regra$check_sql, "`")
      pointblank::info_columns(
        informanteAtual,
        columns = regra$column,
        descricao = if(nzchar(regra$description)) regra$description else "-",
        lineage = regra$lineage,
        tipo = paste0("`", regra$data_type, "`", if(isTRUE(regra$not_null)) ", obrigatória" else ""),
        regra = regraTexto
      )
    },
    x = regras,
    init = informant
  )

  ## Secoes gerais
  # Normas de referencia, origem das regras e observacoes
  informant <- Reduce(
    f = function(informanteAtual, chave){
      secao <- textos$sections[[chave]]
      do.call(
        what = pointblank::info_section,
        args = c(list(x = informanteAtual, section_name = secao$title), stats::setNames(list(secao$text), chave))
      )
    },
    x = names(textos$sections),
    init = informant
  )

  ## Relatorio
  # Dimensoes da tabela e gravacao em HTML
  informant <- pointblank::incorporate(informant)
  arquivoInformant <- file.path(
    modelRunConfig$paths$reportsPath,
    paste0("POINTBLANK_INFO_", modelRunConfig$idModel, ".html")
  )
  # Exporta o relatorio descritivo em HTML
  pointblank::export_report(informant, filename = arquivoInformant, quiet = TRUE)

  ## Retorno
  # Caminho do relatorio
  return(arquivoInformant)
}
####
## Fim
#
