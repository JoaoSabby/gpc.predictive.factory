#' @title Publicar o Model Card do Modelo em PDF
#'
#' @usage
#' PublishVetiverModelCard(
#'   vetiverModel,
#'   performanceMetrics,
#'   featureImportance,
#'   splitSet,
#'   modelRunConfig
#' )
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Gera o model card do modelo em PDF, nas seções propostas por Mitchell et al. (2019),
#' a partir do objeto vetiver, das métricas do holdout, da importância das features e do
#' texto da learning task, e devolve o caminho do arquivo (artefato
#' `VETIVER_MODEL_CARD`).
#'
#' @details
#' O model card documenta o que o modelo é, para que serve, como foi avaliado e quais são
#' os seus limites. As seções seguem Mitchell et al. (2019), adotadas pelo template de
#' model card do vetiver:
#'
#' | Seção | Origem do conteúdo |
#' |---|---|
#' | Detalhes do modelo | objeto vetiver e configuração da execução |
#' | Uso pretendido | `model_card.yaml` da learning task |
#' | Fatores relevantes | `model_card.yaml` da learning task |
#' | Métricas | holdout (`EvaluateModel()`), com frases-modelo do `model_card.yaml` |
#' | Dados de treino e de avaliação | `im.SPLIT_SET` e `model_card.yaml` |
#' | Análises quantitativas | importância das features e frases-modelo |
#' | Considerações éticas | `model_card.yaml` da learning task |
#' | Ressalvas e recomendações | `model_card.yaml` da learning task |
#'
#' O texto de cada learning task fica em `model_card.yaml`, na subpasta `Sources/` do projeto da
#' learning task, e é escrito uma única vez. Os textos aceitam marcadores entre chaves,
#' preenchidos com os valores da execução por `glue::glue_data()`:
#'
#' | Marcador | Valor |
#' |---|---|
#' | `{pr_auc}`, `{roc_auc}`, `{sensitivity}`, `{specificity}`, `{accuracy}` | métricas no holdout |
#' | `{threshold}` | limiar da classe positiva |
#' | `{prevalence_train}`, `{prevalence_test}` | proporção de eventos no treino e no holdout |
#' | `{pr_auc_lift}` | razão entre a PR-AUC e a PR-AUC de um classificador aleatório |
#' | `{n_train}`, `{n_test}` | clientes no treino e no holdout |
#' | `{n_features}`, `{top_features}` | features usadas e as cinco de maior gain |
#' | `{target}`, `{data_referencia}`, `{prediction_horizon}` | definição do modelo |
#' | `{summary_window}`, `{landmark_window}` | janelas temporais |
#'
#' A PR-AUC de um classificador aleatório é igual à prevalência do evento; a razão
#' `{pr_auc_lift}` mede, de forma objetiva, quanto o modelo supera o acaso. O PDF é
#' renderizado do template `Sources/model_card_template.Rmd` com o `rmarkdown` e o
#' XeLaTeX.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(PublishVetiverModelCard, prefix = "##", code = FALSE,
#'   narrow = TRUE), "PublishVetiverModelCard_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(PublishVetiverModelCard, max_depth = 2,
#'   show_imports = "packages", lines = FALSE), "PublishVetiverModelCard_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.2.0 do projeto, em estágio homologado.
#'
#' @section Efeitos Colaterais:
#' - grava `VETIVER_MODEL_CARD_<idModel>.pdf` em `modelRunConfig$paths$reportsPath`.
#'
#' @param vetiverModel Lista devolvida por `PublishVetiverModel()`.
#' @param performanceMetrics Data frame com `METRIC` e `ESTIMATE`, devolvido por
#'   `EvaluateModel()`.
#' @param featureImportance Data frame devolvido por
#'   `EvaluateModelFeatureImportanceXGBoost()`.
#' @param splitSet Nome da tabela em `im` devolvido por `ResampleDataModel()`.
#' @param modelRunConfig Lista de configuração da execução
#'   (`LoadPredictiveModelRunConfig()`).
#'
#' @returns Caminho do arquivo PDF do model card.
#'
#' @family Publicação do Modelo
#'
#' @seealso \code{\link{PublishVetiverModel}},
#'   \code{\link{EvaluateModelFeatureImportanceXGBoost}},
#'   \code{\link{Publish_ML_MODEL_ARTIFACT}}
#'
#' @references
#' Mitchell, M.; Wu, S.; Zaldivar, A.; Barnes, P.; Vasserman, L.; Hutchinson, B.;
#' Spitzer, E.; Raji, I. D.; Gebru, T. (2019). Model Cards for Model Reporting.
#' Proceedings of the Conference on Fairness, Accountability, and Transparency, 220-229.
#' \url{https://doi.org/10.1145/3287560.3287596}
#'
#' Posit. vetiver: Model Cards. \url{https://vetiver.posit.co/learn-more/model-card.html}
#'
#' Saito, T.; Rehmsmeier, M. (2015). The Precision-Recall Plot Is More Informative than
#' the ROC Plot When Evaluating Binary Classifiers on Imbalanced Datasets. PLOS ONE,
#' 10(3), e0118432. \url{https://doi.org/10.1371/journal.pone.0118432}
#'
#' @examples
#' \dontrun{
#' arquivoCard <- PublishVetiverModelCard(
#'   vetiverModel, performanceMetrics, featureImportance, splitSet, modelRunConfig
#' )
#' }
#'
#' @importFrom bit64 as.integer64
#' @importFrom DBI dbGetQuery
#' @importFrom stringi stri_replace_all_regex
#' @importFrom stringr str_pad
#' @importFrom glue glue glue_data
#' @importFrom pins board_folder
#' @importFrom rmarkdown pdf_document render
#' @importFrom stats setNames
#' @importFrom utils head
#' @importFrom vetiver vetiver_pin_read
#' @importFrom yaml read_yaml
#'
#' @export
PublishVetiverModelCard <- function(
    vetiverModel,
    performanceMetrics,
    featureImportance,
    splitSet,
    modelRunConfig
){
  ## Objeto vetiver
  # Le a versao gravada por PublishVetiverModel()
  modeloVetiver <- vetiver::vetiver_pin_read(
    board = pins::board_folder(vetiverModel$board, versioned = TRUE),
    name = vetiverModel$name,
    version = vetiverModel$version
  )

  ## Texto da learning task
  # Arquivo Sources/model_card.yaml no projeto da learning task
  textoCard <- yaml::read_yaml(
    file.path(Sys.getenv("DirProjetos"), modelRunConfig$projeto_preditivo, "Sources", "model_card.yaml")
  )

  ## Valores da execucao
  # Proporcao de eventos e tamanho de cada parte da divisao
  divisao <- DBI::dbGetQuery(
    conn = DuckdbConnection(),
    statement = glue::glue("
      SELECT SPLIT_ROLE, COUNT(*) AS N, AVG(CAST(TARGET AS DOUBLE)) AS PREVALENCIA
      FROM im.{splitSet}
      GROUP BY SPLIT_ROLE
    ")
  )
  # Separa as linhas de treino (TRAIN e VALID) e de teste (TEST)
  treino <- divisao[divisao$SPLIT_ROLE != "TEST", , drop = FALSE]
  teste <- divisao[divisao$SPLIT_ROLE == "TEST", , drop = FALSE]
  # Metricas do holdout indexadas pelo nome
  metrica <- stats::setNames(as.numeric(performanceMetrics$ESTIMATE), performanceMetrics$METRIC)
  prevalenciaTeste <- teste$PREVALENCIA[1L]
  # Metricas com quatro casas decimais, sem format(): inteiro escalado e casas completadas
  metricasQuatroCasas <- round(10000 * c(
    pr_auc = metrica[["pr_auc"]],
    roc_auc = metrica[["roc_auc"]],
    sensitivity = metrica[["sens"]],
    specificity = metrica[["spec"]],
    accuracy = metrica[["accuracy"]],
    prevalence_train = sum(treino$N * treino$PREVALENCIA) / sum(treino$N),
    prevalence_test = prevalenciaTeste
  ))
  textoQuatroCasas <- stats::setNames(
    as.character(glue::glue(
      "{metricasQuatroCasas %/% 10000}.",
      "{stringr::str_pad(metricasQuatroCasas %% 10000, width = 4L, pad = '0')}"
    )),
    names(metricasQuatroCasas)
  )
  # Lift da PR AUC com uma casa decimal
  liftUmaCasa <- round(10 * metrica[["pr_auc"]] / prevalenciaTeste)
  # Contagens com ponto como separador de milhar, a partir do inteiro completo
  contagens <- stringi::stri_replace_all_regex(
    str = as.character(bit64::as.integer64(c(sum(treino$N), sum(teste$N)))),
    pattern = "(?<=[0-9])(?=([0-9]{3})+$)",
    replacement = "."
  )
  valores <- list(
    pr_auc = textoQuatroCasas[["pr_auc"]],
    roc_auc = textoQuatroCasas[["roc_auc"]],
    sensitivity = textoQuatroCasas[["sensitivity"]],
    specificity = textoQuatroCasas[["specificity"]],
    accuracy = textoQuatroCasas[["accuracy"]],
    threshold = GetOption("predy_positive_class_threshold"),
    prevalence_train = textoQuatroCasas[["prevalence_train"]],
    prevalence_test = textoQuatroCasas[["prevalence_test"]],
    pr_auc_lift = as.character(glue::glue("{liftUmaCasa %/% 10}.{liftUmaCasa %% 10}")),
    n_train = contagens[1L],
    n_test = contagens[2L],
    n_features = nrow(featureImportance),
    top_features = paste(utils::head(featureImportance$feature, 5L), collapse = ", "),
    target = modelRunConfig$configs$targetModel,
    data_referencia = modelRunConfig$configs$dataReferencia,
    prediction_horizon = modelRunConfig$configs$predictionHorizon,
    summary_window = modelRunConfig$configs$summaryWindow,
    landmark_window = modelRunConfig$configs$landmarkWindow
  )
  # Marcadores dos textos substituidos pelos valores da execucao
  textoCard <- rapply(
    textoCard,
    function(texto) as.character(glue::glue_data(valores, texto)),
    classes = "character",
    how = "replace"
  )

  ## Renderizacao
  # Template do model card em Sources, renderizado em PDF com XeLaTeX
  arquivoCard <- file.path(
    modelRunConfig$paths$reportsPath,
    paste0("VETIVER_MODEL_CARD_", modelRunConfig$idModel, ".pdf")
  )
  # Renderiza o template R Markdown do model card em PDF (XeLaTeX)
  rmarkdown::render(
    input = file.path(Sys.getenv("DirProjetos"), "gpc.predictive.factory", "Sources", "model_card_template.Rmd"),
    output_format = rmarkdown::pdf_document(latex_engine = "xelatex", toc = FALSE),
    output_file = basename(arquivoCard),
    output_dir = dirname(arquivoCard),
    intermediates_dir = tempdir(),
    params = list(
      v = modeloVetiver,
      card = textoCard,
      valores = valores,
      metricas = performanceMetrics,
      importancia = featureImportance,
      divisao = divisao,
      config = modelRunConfig
    ),
    envir = new.env(),
    quiet = TRUE
  )

  ## Retorno
  # Caminho do PDF
  return(arquivoCard)
}
####
## Fim
#
