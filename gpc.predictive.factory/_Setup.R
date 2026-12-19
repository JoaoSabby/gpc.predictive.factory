#' @title Inicialização do Ambiente da Predictive Factory
#'
#' @description
#' Prepara a sessão do R para executar a predictive.factory e as learning tasks: carrega
#' o ambiente corporativo do HPC, os pacotes, as funções dos projetos, os metadados do
#' banco de dados, as opções da execução e a configuração do modelo.
#'
#' @details
#' É executado por `source("_Setup.R")` no início de cada sessão e por `tar_source()` no
#' `_targets.R`, de modo que os processos do `targets` e dos workers `crew` partam do
#' mesmo ambiente. As etapas, na ordem do arquivo:
#'
#' 1. fixa `R_LIBS_USER` e `R_LIBS_SITE` na biblioteca corporativa
#'     (`/opt/hpc/R/library-latest`) e libera memória com `gc()`;
#' 1. no console do RStudio, importa as variáveis exportadas por
#'     `/opt/hpc/scripts/config_hpc.sh`, descartando as variáveis de controle de sessão,
#'     e carrega `/opt/hpc/R/.Renviron` e `/opt/hpc/R/.Rprofile`;
#' 1. fora do RStudio, carrega o `.Renviron` e o `.Rprofile` corporativos uma única vez,
#'     controlado pela opção `profile_loaded`;
#' 1. lê os parâmetros do sistema (`parSys`) e carrega os pacotes com `pacman::p_load()`,
#'     com carga prévia da biblioteca compartilhada do `duckdb`;
#' 1. resolve conflitos de nomes de funções e carrega, por `sys.source()`, as funções de
#'     `gpc.gerais/Funcoes`, `gpc.predictive.factory/Funcoes` e `Funcoes` da pasta de
#'     trabalho (a learning task), opcionalmente compiladas com `compiler::cmpfun()`
#'     (opção `setup_compile_functions`);
#' 1. carrega os metadados do banco (`MetadadosDatabase`) quando existem e, no servidor
#'     de desenvolvimento (`ludu`), executa `BackupSetup()`;
#' 1. carrega a configuração do modelo (`LoadPredictiveModelRunConfig()`) e fixa a
#'     semente aleatória em `42`. As opções `predy_*` são lidas por `GetOption()` da
#'     tabela `im.ML_LIBRARY_OPTION`, carregada por `SetOptions()` em `RunPipeline()`.
#'
#' Dependências externas: variável de ambiente `DirProjetos`, scripts e arquivos de
#' configuração em `/opt/hpc` e opção `parSys` definida pelo `.Rprofile` corporativo.
#'
#' @references
#' R Core Team. R: A Language and Environment for Statistical Computing. Startup.
#' \url{https://stat.ethz.ch/R-manual/R-devel/library/base/html/Startup.html}
#'
#' Rinker, T. W.; Kurkiewicz, D. pacman: Package Management for R.
#' \url{https://github.com/trinker/pacman}
#'
#' Landau, W. M. (2021). The targets R package: a dynamic Make-like function-oriented
#' pipeline toolkit for reproducibility and high-performance computing. Journal of Open
#' Source Software, 6(57), 2959. \url{https://doi.org/10.21105/joss.02959}
#'
#' @md
#'
#' @author
#' {{< include /docs/authors.qmd >}}

#####
## Script inicializacao de ambiente Predictive Factory
#

#### Inicializacoes Gerais ####
Sys.setenv(R_LIBS_USER = "/opt/hpc/R/library-latest")
Sys.setenv(R_LIBS_SITE = "/opt/hpc/R/library-latest")

# Biblioteca corporativa de pacotes no inicio do caminho de busca
invisible(.libPaths(c(
  Sys.getenv("R_LIBS_USER"), Sys.getenv("R_LIBS_SITE")
)))

# Libera memoria
invisible(gc(full = TRUE, reset = TRUE, verbose = FALSE))

# Se esta no console do RStudio
if(rstudioapi::isAvailable()){

  # Define o caminho absoluto do script bash de configuracao no diretorio do usuario
  scriptBashHPC <- "/opt/hpc/scripts/config_hpc.sh"

  # Verifica se o script bash existe no sistema de arquivos antes da execucao
  if(file.exists(scriptBashHPC)){

    # Cria um caminho de arquivo temporario exclusivo para receber o dump do ambiente
    fileTempRenviron <- tempfile(pattern = "env_dump_", fileext = ".Renviron")

    # Monta comando bash ativando auto-export (set -a) e suprimindo o banner hpc
    comandoDump <- sprintf(
      paste0(
        "bash -c 'set -a; source %s >/dev/null 2>&1; ",
        "export -p | sed -E \"s/^declare -x //; s/^export //\" > %s'"
      ),
      shQuote(scriptBashHPC),
      shQuote(fileTempRenviron)
    )

    # Executa a extracao no sistema operacional gerando o arquivo formatado
    system(comandoDump, intern = FALSE)

    # Verifica se o arquivo temporario foi gerado e possui conteudo valido
    if(file.exists(fileTempRenviron) && file.info(fileTempRenviron)$size > 0){

      # Le todas as linhas geradas pelo comando export do bash
      linhas_env <- readLines(fileTempRenviron, warn = FALSE)

      # Define padrao regex das variaveis de controle de sessao que causam conflito no R
      padrao_ignorar <- "^(_|PWD|OLDPWD|SHLVL|R_SESSION_TMPDIR|R_HISTFILE|IFS)="

      # Filtra o vetor mantendo todas as demais variaveis do ambiente e do script
      linhas_filtradas <- linhas_env[!grepl(padrao_ignorar, linhas_env)] |>
        unique() |>
        setdiff(c(""))

      # Sobrescreve o arquivo temporario apenas com as variaveis seguras
      writeLines(linhas_filtradas, fileTempRenviron)

      # Carrega e reinclui todas as variaveis diretamente no motor C do R
      suppressWarnings(readRenviron(fileTempRenviron))

      # Remove o arquivo temporario do sistema de arquivos apos a leitura
      unlink(fileTempRenviron)
    }
  }

  # Garante a carga do ambiente hpc
  readRenviron("/opt/hpc/R/.Renviron")
  source("/opt/hpc/R/.Rprofile")
}

# Se nao carregou o .Rprofile
if(!getOption("profile_loaded", FALSE)){

  # Recarga do .Renviron
  readRenviron("/opt/hpc/R/.Renviron")

  # Recarga do .Rprofile
  sys.source(
    file = "/opt/hpc/R/.Rprofile",
    envir = targets::tar_option_get("envir"),
    chdir = FALSE,
    keep.source = TRUE,
    keep.parse.data = TRUE
  )

  # Indica que carregou
  options(profile_loaded = TRUE)
}

# Parametro do sistema
parSys <- getOption("parSys")

# Biblioteca basica
library(pacman, warn.conflicts = FALSE, quietly = TRUE, verbose = FALSE)

# Se nao carregou a do duckdb
if(!isNamespaceLoaded("duckdb")){
  dyn.load(system.file("libs/duckdb.so", package = "duckdb"), local = FALSE)
  p_load(duckdb)
}

# Pacotes basicos
p_load(
  pacman, tictoc, cli, glue, crayon, rlang, compiler, tibbleprint,
  autometric, logger, options, ps, sessioninfo,
  collapse, kit, cheapr, Rfast,
  RhpcBLASctl, Rcpp, RcppParallel, parallel, parallelly, future, furrr, mirai, crew, mori,
  DBI, ROracle, dbplyr, blob, bit64,
  data.table, dtplyr, tibble, tidyr, dplyr, purrr, pillar, hms, stringr, lubridate, magrittr,
  jsonlite, qs2, duckdb, duckplyr, arrow
)

# Resolucao de conflitos entre nomes de funcoes
sys.source(file.path(Sys.getenv("DirProjetos"), "gpc.gerais/Sources/ResolveFunctionNameConflict.R"))

#### Carrega funcoes ####
purrr::walk(
  .x = list.files(
    path = c(
      file.path(Sys.getenv("DirProjetos"), "/gpc.gerais/Funcoes", fsep = ""),
      file.path(Sys.getenv("DirProjetos"), "/gpc.predictive.factory/Funcoes", fsep = ""),
      file.path(getwd(), "/Funcoes", fsep = "")
    ) |>
      kit::funique(),
    pattern = ".*\\.R$",
    all.files = FALSE,
    full.names = TRUE,
    recursive = FALSE,
    ignore.case = TRUE,
    include.dirs = FALSE
  ),
  .f = \(functionFile){
    tryCatch(
      expr = sys.source(
        file = functionFile,
        envir = .GlobalEnv,
        chdir = FALSE,
        keep.source = FALSE,
        keep.parse.data = FALSE
      ),
      error = function(e) stop(glue::glue_col("{red Erro na carga da função do arquivo:\n{bold {functionFile}}}\n{conditionMessage(e)}"), call. = FALSE)
    )

    # Se deve compilar as funcoes
    if(getOption("setup_compile_functions", FALSE)){

      # Nome da funcao
      functionName <- tools::file_path_sans_ext(basename(functionFile))

      # Compila funcao
      assign(
        x = functionName,
        value = compiler::cmpfun(get(functionName, envir = targets::tar_option_get("envir"))),
        envir = .GlobalEnv
      )
    }

    invisible()
  }
)

# Arquivo de Metadados
arquivoMetadadoDatabase <- ArquivoRdata(
  projeto = "gpc.gerais",
  arquivo = "MetadadosDatabase"
)

# Se existe metadadosDatabase
if(file.exists(arquivoMetadadoDatabase)){
  # Carrega metadados Database
  load(arquivoMetadadoDatabase)
}

# Se em ambiente de desenvolvimento
if(parSys$NomeServidor == "ludu"){
  BackupSetup()
}

# Carrega configuracoes de execucao do modelo
modelRunConfig <- LoadPredictiveModelRunConfig()

# Fixa o Random Number Generation
# RNGkind("L'Ecuyer-CMRG")
# set.seed(42L, "L'Ecuyer-CMRG")
set.seed(42L)

####
## Fim
#
