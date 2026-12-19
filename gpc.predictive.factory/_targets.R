#' @title Orquestrador do Pipeline da Predictive Factory
#'
#' @description
#' Script `_targets.R` do pacote `targets`: inicializa o ambiente, define as opções
#' globais do orquestrador e monta o grafo de dependências (DAG) do pipeline preditivo.
#'
#' @details
#' É chamado por `targets::tar_make()` em `RunPipeline()`, com o store do modelo, e opera
#' de forma independente da learning task: os parâmetros chegam pela configuração da
#' execução (`modelRunConfig`), carregada pelo `_Setup.R`. As etapas:
#'
#' 1. carrega `pacman`, `options`, `targets`, `tarchetypes` e `crew`, e executa o
#'     `_Setup.R` da predictive.factory por `tar_source()`;
#' 1. exibe o banner da execução (`ShowStartupBanner()`);
#' 1. define as opções globais com `tar_option_set()`: memória transitória com coleta de
#'     lixo, repositório local, formato `qs`, interrupção no primeiro erro, execução no
#'     processo principal por padrão, controller group `crew`
#'     (`CreateCrewControllerGroup()`, com o controller `GenerateFeatureLineage` como
#'     recurso padrão), pacotes dos nodes e semente `42`;
#' 1. monta o pipeline com `BuildPipeline()`.
#'
#' O cabeçalho original declara que o arquivo pertence ao núcleo da arquitetura e não
#' deve ser alterado.
#'
#' @references
#' Landau, W. M. (2021). The targets R package: a dynamic Make-like function-oriented
#' pipeline toolkit for reproducibility and high-performance computing. Journal of Open
#' Source Software, 6(57), 2959. \url{https://doi.org/10.21105/joss.02959}
#'
#' Landau, W. M. crew: A Distributed Worker Launcher Framework.
#' \url{https://wlandau.github.io/crew/}
#'
#' @md
#'
#' @author
#' {{< include /docs/authors.qmd >}}

####
### Motor Central de Orquestracao Predictive Factory (predy)
##
# Descricao: Orquestrador universal do pacote targets. Este script opera
# de forma agnostica, recebendo os parametros injetados pelo caso de uso
# cliente para compilar e executar o grafo de dependencias (DAG) em background
# ATENCAO: Este arquivo pertence ao nucleo da arquitetura e nao deve ser alterado

pacman::p_load(pacman, options, targets, tarchetypes, crew, install = FALSE)
tar_source(file.path(Sys.getenv("DirProjetos"), "/gpc.predictive.factory/_Setup.R"))

# Exibe Banner de Startup
ShowStartupBanner(modelRunConfig)

# Configuracao global do orquestrador
tar_option_set(
  memory = "transient",
  garbage_collection = TRUE,
  repository = "local",
  repository_meta = "local",
  format = "qs",
  library = Sys.getenv("R_LIBS_USER"),
  error = "stop",
  deployment = "main",
  controller = CreateCrewControllerGroup(),
  resources = tar_resources(
    crew = tar_resources_crew(
      controller = "GenerateFeatureLineage"
    )
  ),
  # Pacotes carregados pelos workers
  packages = c(
    "xgboost", "butcher",
    "tidymodels", "themis", "finetune",
    "crew", "future", "furrr", "RhpcBLASctl", "parallel",
    "parallelly", "mori",
    "qs2", "progressr",
    "DBI", "dbplyr", "ROracle", "duckdb", "rBayesianOptimization",
    "tidyverse", "magrittr", "options",
    "compiler", "glue", "sbyadanear", "sbyops",
    "cli", "logger", "kit", "coop", "Rfast", "collapse",
    "crayon", "Rcpp", "RcppParallel", "rlang",
    "targets", "tarchetypes", "cheapr",
    "data.table", "dtplyr", "mltools", "splitTools"
  ),
  # Formato de armazenamento e recuperacao dos targets e semente aleatoria do pipeline
  storage = "main",
  retrieval = "auto",
  seed = 42L
)

# Construcao do pipeline preditivo
BuildPipeline()

####
## Fim
#
