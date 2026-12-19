#' Instala pacotes R com suporte a compiladores GCC ou Intel oneAPI
#'
#' @description
#' Instala um ou mais pacotes R a partir do CRAN ou de um repositorio Git,
#' aplicando o compilador e as flags de otimizacao corretos via
#' \code{withr::with_makevars()}. O compilador e selecionado por meio de
#' variaveis de ambiente, sem necessidade de hardcodar caminhos.
#'
#' @details
#' ## Selecao do compilador
#'
#' A selecao do Makevars e feita por variaveis de ambiente:
#'
#' \describe{
#'   \item{\code{compile = "gcc"}}{
#'     Le o caminho de \code{R_MAKEVARS_USER}. Se nao definida, usa o
#'     padrao nativo do R: \file{~/.R/Makevars}.
#'   }
#'   \item{\code{compile = "intel"}}{
#'     Le o caminho de \code{R_MAKEVARS_INTEL}, que deve ser definida no
#'     \file{.Renviron} apontando para o \file{Makevars.intel}. Se a
#'     variavel nao existir, a funcao para com erro explicativo.
#'   }
#' }
#'
#' ## Parse do Makevars
#'
#' O arquivo Makevars e lido e convertido em uma \code{list} nomeada
#' compativel com \code{withr::with_makevars()}. O parser:
#' \itemize{
#'   \item Ignora comentarios (\code{#}) e linhas em branco.
#'   \item Junta linhas com continuacao \code{\\} em uma unica string.
#'   \item Divide cada linha no primeiro \code{=} encontrado.
#'   \item Resolve referencias internas do tipo \code{$(OPTFLAGS)}
#'         iterativamente ate nao restar referencias pendentes.
#' }
#'
#' ## Instalacao via CRAN
#'
#' Usa \code{\link[utils]{install.packages}} com \code{type = "source"},
#' forcando compilacao local para que as flags do Makevars sejam aplicadas.
#' A instalacao e silenciosa (\code{verbose = FALSE}) e exibe apenas uma
#' barra de progresso por pacote via \pkg{cli}.
#'
#' ## Instalacao via Git
#'
#' Usa \code{\link[remotes]{install_git}} com \code{build = TRUE},
#' \code{type = "source"} e \code{force = TRUE}. Requer o pacote
#' \pkg{remotes} instalado.
#'
#' ## Log de erros
#'
#' Erros de instalacao sao capturados e gravados no arquivo
#' \file{install_packages.log} no diretorio definido pela variavel de
#' ambiente \code{R_LOG_FILE}. Se \code{R_LOG_FILE} nao estiver definida,
#' a funcao para com erro antes de tentar qualquer instalacao.
#'
#' ## Pre-requisitos para \code{compile = "intel"}
#'
#' O ambiente Intel oneAPI deve estar ativo antes de iniciar o R:
#' \preformatted{
#'   source /opt/intel/oneapi/setvars.sh
#'   export CC=icx CXX=icpx
#' }
#' A exportacao de \code{CC}/\code{CXX} no shell e necessaria para que o
#' \code{cmake} interno do \pkg{lightgbm} tambem use \code{icx}/\code{icpx},
#' pois o cmake le variaveis de shell, nao o Makevars do R.
#'
#' @param pkgs \code{character}. Vetor com os nomes dos pacotes a instalar.
#'   Para instalacao via CRAN, os nomes devem corresponder exatamente ao
#'   nome do pacote no repositorio. Para instalacao via Git, os nomes sao
#'   usados apenas para exibicao no progresso e no log.
#'
#' @param compile \code{character(1)}. Compilador a utilizar na compilacao
#'   dos pacotes. Use \code{"gcc"} (padrao) para compilar com GCC via
#'   \code{R_MAKEVARS_USER}, ou \code{"intel"} para compilar com Intel
#'   oneAPI (\code{icx}/\code{icpx}/\code{ifx}) via \code{R_MAKEVARS_INTEL}.
#'
#' @param git \code{character(1)} ou \code{NULL}. URL do repositorio Git
#'   a instalar via \code{remotes::install_git()}. Quando \code{NULL}
#'   (padrao), a instalacao e feita via CRAN com
#'   \code{install.packages()}. Exemplo:
#'   \code{"https://github.com/JoaoSabby/sbyadanear.git"}.
#'
#' @param lib \code{character(1)} ou \code{NULL}. character vector giving 
#'   the library directories where to install the packages. Recycled as
#'   needed. If missing, defaults to the first element of .libPaths().
#'
#' @return \code{invisible(NULL)}. A funcao e chamada pelo efeito colateral
#'   de instalar os pacotes. Retorna \code{NULL} de forma invisivel.
#'
#' @examples
#' \dontrun{
#' # CRAN com GCC (padrao)
#' InstallPackages(c("dplyr", "tidyr"))
#'
#' # CRAN com Intel oneAPI
#' InstallPackages(c("xgboost", "lightgbm", "Matrix", "Rcpp"), compile = "intel")
#'
#' # Git com GCC
#' InstallPackages(
#'   pkgs = "sbyadanear",
#'   git  = "https://github.com/JoaoSabby/sbyadanear.git"
#' )
#'
#' # Git com Intel oneAPI
#' InstallPackages(
#'   pkgs    = "sbyadanear",
#'   compile = "intel",
#'   git     = "https://github.com/JoaoSabby/sbyadanear.git"
#' )
#' }
#'
#' @seealso
#' \code{\link[withr]{with_makevars}},
#' \code{\link[utils]{install.packages}},
#' \code{\link[remotes]{install_git}},
#' \code{\link[cli]{cli_progress_bar}}
#'
#' @importFrom withr with_makevars
#' @importFrom cli cli_h1 cli_alert_info cli_alert_success cli_alert_danger
#' @importFrom cli cli_progress_bar cli_progress_update cli_progress_done
#'
#' @export
InstallPackages <- function(
    pkgs,
    git = NULL,
    lib = Sys.getenv("R_LIBS_USER")
){
  
  # Validacao pkgs deve ser character nao vazio
  if(!is.character(pkgs) || length(pkgs) == 0L){
    cli::cli_abort("{.arg pkgs} deve ser um {.cls character} vector nao vazio")
  }
  
  # Validacao git deve ser NULL ou uma unica URL
  if(!is.null(git) && (!is.character(git) || length(git) != 1L || !nzchar(trimws(git)))){
    cli::cli_abort("{.arg git} deve ser {.val NULL} ou uma unica URL de repositorio Git")
  }
  
  # Validacao lib deve ser NULL ou uma unica URL
  if(!is.null(lib) && (!is.character(lib) || length(lib) != 1L || !nzchar(trimws(lib)))){
    cli::cli_abort("{.arg lib} deve ser {.val NULL} ou uma unico caminho de diretório")
  }
  
  # Validacao e normalizacao do argumento compile
  # match.arg() aceita abreviacao e gera erro automatico se invalido
  compile <- match.arg(compile)
  
  # Validacao R_LOG_FILE deve estar definida no .Renviron
  # O log de erros sera gravado em: <R_LOG_FILE>/install_packages.log
  logDir <- Sys.getenv("R_LOG_FILE", unset = "")
  if(!nzchar(logDir)){
    cli::cli_abort(
      c(
        "A variavel de ambiente {.envvar R_LOG_FILE} nao esta definida",
        "i" = "Adicione ao {.file .Renviron}: {.code R_LOG_FILE=/caminho/para/logs/}"
      )
    )
  }
  
  # Monta o caminho completo do arquivo de log
  logFile <- file.path(path.expand(logDir), "install_packages.log")
  
  # Selecao do caminho do Makevars conforme o compilador solicitado
  # R_MAKEVARS_USER  : variavel nativa do R; aponta para o Makevars padrao
  # R_MAKEVARS_INTEL : variavel customizada definida no .Renviron, apontando
  makevarsPath <- switch(
    compile,
    gcc = {
      pathFromEnv <- Sys.getenv("R_MAKEVARS_USER", unset = "")
      if(nzchar(pathFromEnv)) pathFromEnv else file.path("~", ".R", "Makevars")
    },
    intel = {
      pathFromEnv <- Sys.getenv("R_MAKEVARS_INTEL", unset = "")
      if(!nzchar(pathFromEnv)){
        cli::cli_abort(
          c(
            "{.code compile = \"intel\"} requer {.envvar R_MAKEVARS_INTEL} definida",
            "i" = "Adicione ao {.file .Renviron}: {.code R_MAKEVARS_INTEL=~/.R/Makevars.intel}"
          )
        )
      }
      pathFromEnv
    }
  )
  
  # Expande ~ e verifica existencia do arquivo Makevars
  makevarsPath <- path.expand(makevarsPath)
  if(!file.exists(makevarsPath)){
    cli::cli_abort(
      c(
        "Makevars nao encontrado: {.path {makevarsPath}}",
        "i" = "Verifique o caminho na variavel de ambiente correspondente"
      )
    )
  }
  
  # Parse do Makevars
  makevarsLines <- readLines(makevarsPath, warn = FALSE)
  
  # Remove comentarios (linhas comecando com #) e linhas em branco
  makevarsLines <- makevarsLines[!grepl("^\\s*#", makevarsLines)]
  makevarsLines <- makevarsLines[nzchar(trimws(makevarsLines))]
  
  # Junta linhas com continuacao "\" em uma unica string
  joinedLines <- character()
  lineBuffer  <- ""
  for(currentLine in makevarsLines){
    if(grepl("\\\\$", currentLine)){
      # Remove o "\" final e acumula com espaco separador
      lineBuffer <- paste0(lineBuffer, sub("\\\\$", " ", currentLine))
    } else {
      lineBuffer  <- paste0(lineBuffer, currentLine)
      joinedLines <- c(joinedLines, trimws(lineBuffer))
      lineBuffer  <- ""
    }
  }
  # Captura eventual buffer restante (arquivo termina com "\")
  if(nzchar(trimws(lineBuffer))){
    joinedLines <- c(joinedLines, trimws(lineBuffer))
  }
  
  # Filtra apenas linhas que contenham "=" (atribuicoes)
  joinedLines <- joinedLines[grepl("=", joinedLines)]
  
  if(length(joinedLines) == 0L){
    cli::cli_abort("Makevars em {.path {makevarsPath}} nao possui variaveis validas")
  }
  
  # Divide cada linha no primeiro "=" e cria named list
  parsedEntries <- lapply(joinedLines, function(singleLine){
    equalPos  <- regexpr("=", singleLine)
    entryName <- trimws(substr(singleLine, 1L, equalPos - 1L))
    entryVal  <- trimws(substr(singleLine, equalPos + 1L, nchar(singleLine)))
    list(name = entryName, value = entryVal)
  })
  
  makevarsFlags <- stats::setNames(
    lapply(parsedEntries, `[[`, "value"),
    sapply(parsedEntries, `[[`, "name")
  )
  
  # Resolve referencias internas do tipo $(OPTFLAGS) iterativamente.
  # Cada passagem substitui referencias conhecidas; repete ate estabilizar
  # ou atingir o limite de 10 iteracoes (evita loop infinito).
  for(iterIdx in seq_len(10L)){
    
    anyChange <- FALSE
    
    for(varName in names(makevarsFlags)){
      currentVal  <- makevarsFlags[[varName]]
      foundRefs   <- regmatches(currentVal, gregexpr("\\$\\([A-Z0-9_]+\\)", currentVal))[[1L]]
      for(ref in foundRefs){
        refKey <- gsub("\\$\\(|\\)", "", ref)
        if(!is.null(makevarsFlags[[refKey]])){
          currentVal <- gsub(ref, makevarsFlags[[refKey]], currentVal, fixed = TRUE)
          anyChange  <- TRUE
        }
      }
      # Normaliza espacos multiplos gerados pelas substituicoes
      makevarsFlags[[varName]] <- trimws(gsub("\\s+", " ", currentVal))
    }
    if(!anyChange) break
  }
  
  # Cabecalho informativo com cli
  cli::cli_h1("InstallPackages")
  cli::cli_alert_info("Compilador : {.strong {toupper(compile)}}")
  cli::cli_alert_info("Makevars   : {.path {makevarsPath}}")
  cli::cli_alert_info("Fonte      : {.strong {ifelse(is.null(git), 'CRAN', git)}}")
  cli::cli_alert_info("Pacotes    : {.pkg {pkgs}}")
  cat("\n")
  
  # Inicializa barra de progresso global (um tick por pacote)
  progressId <- cli::cli_progress_bar(
    name   = "Instalando",
    total  = length(pkgs),
    format = "{cli::pb_spin} {cli::pb_bar} {cli::pb_current}/{cli::pb_total} | {cli::pb_name}: {.pkg {currentPkg}}"
  )
  
  # Processamento dos pacotes
  for(currentPkg in pkgs){
    
    # Atualiza o label da barra antes de instalar
    cli::cli_progress_update(id = progressId)
    
    # Captura qualquer erro ou condicao de aviso durante a instalacao
    installResult <- tryCatch(
      expr = {
        
        # Executa a instalacao com Makevars temporariamente substituido.
        # withr::with_makevars() restaura o arquivo original ao final,
        # mesmo em caso de erro dentro do bloco.
        withr::local_makevars(
          new        = makevarsFlags,
          assignment = "=",
          code       = {
            
            if(!is.null(git)){
              # Instalacao via Git
              if(!requireNamespace("remotes", quietly = TRUE)){
                stop(
                  "O pacote 'remotes' e necessario para instalacao via Git. ",
                  "Instale com: install.packages('remotes')"
                )
              }
              remotes::install_git(
                url   = git,
                build = TRUE,
                type  = "source",
                force = TRUE,
                quiet = TRUE
              )
              
            } else {
              # Instalacao via CRAN
              utils::install.packages(
                pkgs    = currentPkg,
                repos   = "https://cloud.r-project.org/",
                type    = "source",
                verbose = FALSE,
                clean   = TRUE,
                lib = lib
              )
            }
            
          }
        )
        
        # Retorna NULL em caso de sucesso (sem erro)
        NULL
      },
      error = function(errorCondition){
        # Retorna o objeto de erro para tratamento fora do tryCatch
        errorCondition
      }
    )
    
    # Tratamento do resultado: sucesso ou falha
    if(inherits(installResult, "error")){
      
      # Falha: exibe alerta e grava no log
      cli::cli_alert_danger("Falha ao instalar {.pkg {currentPkg}}: {conditionMessage(installResult)}")
      
      # Monta a entrada de log com timestamp, pacote e mensagem de erro
      logTimestamp <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
      logEntry <- paste0(
        "[", logTimestamp, "] ",
        "ERRO | pacote=", currentPkg,
        " | compile=", compile,
        " | fonte=", ifelse(is.null(git), "CRAN", git),
        " | makevars=", makevarsPath,
        " | mensagem=", conditionMessage(installResult),
        "\n"
      )
      
      # Grava no arquivo de log em modo append (nao sobrescreve entradas anteriores)
      cat(logEntry, file = logFile, append = TRUE)
      
    } else {
      
      # Sucesso
      cli::cli_alert_success("{.pkg {currentPkg}} instalado com sucesso")
      
    }
  }
  
  # Finaliza a barra de progresso
  cli::cli_progress_done(id = progressId)
  
  # Funcao sem retorno
  invisible()
}
####
## Fim
# 
