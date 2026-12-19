#' @title Gerar e Organizar a Referência de Funções do Livro
#'
#' @description
#' Gera as páginas de ajuda das funções da Predictive Factory e das learning tasks e
#' atualiza os índices da Referência de funções (parte Implementação do livro).
#'
#' @details
#' Uso, a partir da pasta do livro (`gpc.predictive.factory/docs`):
#'
#' - `Rscript scripts/funcoes.R ..`: gera as páginas e
#'     atualiza os índices;
#' - `Rscript scripts/funcoes.R`: apenas atualiza os índices;
#' - no console R: `Sys.setenv(PF_PROJETO = "..")` e
#'     `source("scripts/funcoes.R", encoding = "UTF-8")`.
#'
#' Entradas:
#'
#' - pasta do projeto (primeiro argumento ou variável `PF_PROJETO`). Quando informada,
#'     a função `RenderRoxygenToQuarto()`, em `Sources/` do projeto, gera uma página
#'     `.qmd` por função em `referencia/funcoes/`. Sem a pasta, as páginas existentes são
#'     mantidas e apenas os índices são refeitos;
#' - `referencia/ordem-pipeline.csv`: etapa de cada função, na ordem do pipeline;
#' - learning tasks: pastas `gpc.predictive.*` irmãs do projeto (exceto a própria
#'     `gpc.predictive.factory`), cada uma com as funções próprias em `Funcoes/`.
#'
#' Saídas:
#'
#' | Arquivo | Conteúdo |
#' |---|---|
#' | `referencia/funcoes/<Funcao>.qmd` | páginas de ajuda das funções |
#' | `referencia/learning-tasks/<task>/*.qmd` | páginas das funções de cada learning task |
#' | `_quarto.yml` | capítulos da Referência de funções, entre os marcadores |
#' | `referencia/_indice-funcoes.qmd` | tabelas por etapa, incluídas em `referencia/index.qmd` |
#' | `_referencia-pdf.qmd` | páginas das funções como seções, para o `ebook_pdf.qmd` |
#'
#' @references
#' Wickham, H. et al. roxygen2: In-Line Documentation for R.
#' \url{https://roxygen2.r-lib.org/}
#'
#' Quarto. Books: Book Structure. \url{https://quarto.org/docs/books/book-structure.html}
#'
#' @md
#'
#' @author
#' {{< include /docs/authors.qmd >}}

# Garante leitura e gravacao em UTF-8
if(!isTRUE(l10n_info()[["UTF-8"]])){
  invisible(Sys.setlocale("LC_CTYPE", "C.UTF-8"))
}

# Parametros de entrada e caminhos fixos do livro
argumentos <- commandArgs(trailingOnly = TRUE)
projetoPath <- if(length(argumentos) > 0L) argumentos[1L] else Sys.getenv("PF_PROJETO", "")
# Caminho absoluto: dirname() e basename() de ".." nao indicam as pastas irmas
if(nzchar(projetoPath)) projetoPath <- normalizePath(projetoPath, mustWork = TRUE)
funcoesDir <- file.path("referencia", "funcoes")
ordemPath <- file.path("referencia", "ordem-pipeline.csv")
marcadorInicio <- "# >>> funcoes: lista gerada por scripts/funcoes.R"
marcadorFim <- "# <<< funcoes"
avisoGerado <- "<!-- Gerado por scripts/funcoes.R a partir de referencia/ordem-pipeline.csv. -->"

# Le o valor de um campo do cabecalho YAML de uma pagina gerada
LerCampoYaml <- function(linhas, campo){
  valor <- sub(paste0("^", campo, ":\\s*"), "", grep(paste0("^", campo, ":"), linhas, value = TRUE))
  if(length(valor) == 0L) return("")
  valor <- sub('^"(.*)"$', "\\1", valor[1L])
  gsub('\\\\"', '"', valor)
}

# Gera as paginas a partir do projeto, quando a pasta e informada
if(nzchar(projetoPath)){
  renderPath <- file.path(projetoPath, "Sources", "RenderRoxygenToQuarto.R")
  if(!file.exists(renderPath)){
    stop("RenderRoxygenToQuarto.R nao encontrado em ", renderPath)
  }
  source(renderPath, encoding = "UTF-8")
  # Funcoes de gpc.gerais, carregadas apenas para os diagramas de funcoes chamadas
  geraisFiles <- list.files(file.path(dirname(projetoPath), "gpc.gerais", "Funcoes"),
                            pattern = "\\.R$", full.names = TRUE)
  RenderRoxygenToQuarto(
    listFunctions = list.files(file.path(projetoPath, "Funcoes"), pattern = "\\.R$",
                               full.names = TRUE),
    pathOutputQmd = funcoesDir,
    dependencyFiles = geraisFiles,
    badgeFiles = file.path("estilo", "lifecycle-homologado.svg")
  )
  # O indice por familia gerado pela funcao e substituido pelo indice por etapa do livro
  unlink(file.path(funcoesDir, "index.qmd"))
}

# Blocos mermaid das paginas: o livro usa execute eval false, entao cada bloco
# precisa de eval true para ser desenhado (sem isso, o codigo aparece como texto)
CorrigirMermaid <- function(arquivo){
  linhas <- readLines(arquivo, encoding = "UTF-8")
  posicoes <- which(linhas == "```{mermaid}")
  posicoes <- posicoes[!vapply(posicoes, function(p) isTRUE(grepl("eval: true", linhas[p + 1L])), logical(1L))]
  if(length(posicoes) == 0L) return(invisible(FALSE))
  novas <- unlist(lapply(seq_along(linhas), function(i){
    if(i %in% posicoes) c(linhas[i], "%%| eval: true", "%%| echo: false") else linhas[i]
  }))
  writeLines(enc2utf8(novas), arquivo, useBytes = TRUE)
  invisible(TRUE)
}

# Paginas disponiveis e ordem definida no CSV
paginas <- tools::file_path_sans_ext(list.files(funcoesDir, pattern = "\\.qmd$"))
paginas <- setdiff(paginas, "index")
invisible(lapply(file.path(funcoesDir, paste0(paginas, ".qmd")), CorrigirMermaid))
ordem <- read.csv(ordemPath, encoding = "UTF-8", stringsAsFactors = FALSE)

# Funcoes do CSV sem pagina sao ignoradas; paginas fora do CSV entram em "Fora do pipeline"
semPagina <- setdiff(ordem$funcao, paginas)
if(length(semPagina) > 0L){
  warning("Sem pagina em referencia/funcoes: ", paste(semPagina, collapse = ", "), call. = FALSE)
}
ordem <- ordem[ordem$funcao %in% paginas, , drop = FALSE]
foraCsv <- setdiff(paginas, ordem$funcao)
if(length(foraCsv) > 0L){
  warning("Fora de referencia/ordem-pipeline.csv (incluidas em 'Fora do pipeline'): ",
          paste(foraCsv, collapse = ", "), call. = FALSE)
  ordem <- rbind(ordem, data.frame(etapa = "Fora do pipeline", funcao = sort(foraCsv)))
}

# Titulo de cada pagina, lido do subtitulo YAML
ordem$titulo <- vapply(ordem$funcao, function(funcao){
  LerCampoYaml(readLines(file.path(funcoesDir, paste0(funcao, ".qmd")), encoding = "UTF-8"),
               "subtitle")
}, character(1L), USE.NAMES = FALSE)

# Learning tasks: paginas das funcoes proprias de cada task, em pastas separadas
tasksDir <- file.path("referencia", "learning-tasks")
tasks <- data.frame(task = character(0L), funcao = character(0L), titulo = character(0L))
if(nzchar(projetoPath)){
  unlink(tasksDir, recursive = TRUE)
  pastasTasks <- list.dirs(dirname(projetoPath), recursive = FALSE)
  pastasTasks <- pastasTasks[grepl("^gpc\\.predictive\\.", basename(pastasTasks)) &
                               basename(pastasTasks) != basename(projetoPath)]
  invisible(lapply(pastasTasks, function(pastaTask){
    # Funcoes da factory e de gpc.gerais entram apenas nos diagramas de funcoes chamadas
    RenderRoxygenToQuarto(
      listFunctions = list.files(file.path(pastaTask, "Funcoes"), pattern = "\\.R$", full.names = TRUE),
      pathOutputQmd = file.path(tasksDir, sub("^gpc\\.predictive\\.", "", basename(pastaTask))),
      dependencyFiles = c(geraisFiles, list.files(file.path(projetoPath, "Funcoes"),
                                                  pattern = "\\.R$", full.names = TRUE)),
      badgeFiles = file.path("estilo", "lifecycle-homologado.svg")
    )
    unlink(file.path(tasksDir, sub("^gpc\\.predictive\\.", "", basename(pastaTask)), "index.qmd"))
  }))
  # Titulo das paginas com o nome da task, pois as funcoes se repetem entre tasks
  invisible(lapply(list.files(tasksDir, pattern = "\\.qmd$", recursive = TRUE, full.names = TRUE),
                   function(paginaTask){
    linhas <- readLines(paginaTask, encoding = "UTF-8")
    linhas <- sub('^title: "(.*)"$', paste0('title: "\\1 · ', basename(dirname(paginaTask)), '"'), linhas)
    writeLines(enc2utf8(linhas), paginaTask, useBytes = TRUE)
  }))
}
# Paginas de cada learning task, com o subtitulo de cada funcao
tasks <- rbind(tasks, do.call(rbind, lapply(list.dirs(tasksDir, recursive = FALSE), function(pastaTask){
  do.call(rbind, lapply(sort(list.files(pastaTask, pattern = "\\.qmd$")), function(arquivo){
    CorrigirMermaid(file.path(pastaTask, arquivo))
    data.frame(
      task = basename(pastaTask),
      funcao = tools::file_path_sans_ext(arquivo),
      titulo = LerCampoYaml(readLines(file.path(pastaTask, arquivo), encoding = "UTF-8"), "subtitle")
    )
  }))
})))

# Atualiza a lista de capitulos da Referencia de funcoes no _quarto.yml, entre os marcadores
quartoYml <- readLines("_quarto.yml", encoding = "UTF-8")
posInicio <- which(trimws(quartoYml) == marcadorInicio)
posFim <- which(trimws(quartoYml) == marcadorFim)
if(length(posInicio) != 1L || length(posFim) != 1L || posFim < posInicio){
  stop("Marcadores da lista de funcoes nao encontrados no _quarto.yml")
}
recuo <- sub("#.*$", "", quartoYml[posInicio])
capitulos <- c(
  paste0(recuo, "- ", funcoesDir, "/", ordem$funcao, ".qmd"),
  paste0(recuo, "- ", tasksDir, "/", tasks$task, "/", tasks$funcao, ".qmd")
)
quartoYml <- c(quartoYml[seq_len(posInicio)], capitulos, quartoYml[posFim:length(quartoYml)])
writeLines(enc2utf8(quartoYml), "_quarto.yml", useBytes = TRUE)

# Indice da Referencia de funcoes: uma tabela por etapa, na ordem do pipeline
etapas <- unique(ordem$etapa)
indice <- c(avisoGerado, unlist(lapply(etapas, function(etapa){
  bloco <- ordem[ordem$etapa == etapa, , drop = FALSE]
  c("", paste0("## ", etapa), "", "| Função | Descrição |", "|---|---|",
    paste0("| [", bloco$funcao, "](funcoes/", bloco$funcao, ".qmd) | ",
           gsub("|", "\\|", bloco$titulo, fixed = TRUE), " |"))
})))
# Tabela das learning tasks
if(nrow(tasks) > 0L){
  indice <- c(indice, "", "## Learning tasks", "", "| Learning task | Função | Descrição |", "|---|---|---|",
              paste0("| `gpc.predictive.", tasks$task, "` | [", tasks$funcao, "](learning-tasks/", tasks$task, "/",
                     tasks$funcao, ".qmd) | ", gsub("|", "\\|", tasks$titulo, fixed = TRUE), " |"))
}
writeLines(enc2utf8(indice), file.path("referencia", "_indice-funcoes.qmd"), useBytes = TRUE)

# Versao para o PDF: cada pagina vira uma secao, sem o cabecalho YAML
pdf <- c(avisoGerado, unlist(lapply(ordem$funcao, function(funcao){
  linhas <- readLines(file.path(funcoesDir, paste0(funcao, ".qmd")), encoding = "UTF-8")
  fimYaml <- which(linhas == "---")[2L]
  corpo <- linhas[(fimYaml + 1L):length(linhas)]
  corpo <- corpo[!grepl("^# .*\\{\\.unnumbered\\}$", corpo)]
  corpo <- sub("^## ", "### ", corpo)
  corpo <- corpo[!grepl("^\\[!\\[", corpo)]
  # Links entre paginas de funcoes viram links para as secoes do proprio PDF
  corpo <- gsub("\\]\\(([A-Za-z0-9_.]+)\\.qmd\\)", "](#fn-\\1)", corpo)
  # Imagens das paginas (fluxogramas do flow) ficam em referencia/funcoes/figures
  corpo <- gsub("](figures/", "](referencia/funcoes/figures/", corpo, fixed = TRUE)
  c("", paste0("## ", funcao, " {#fn-", funcao, " .unnumbered}"), "",
    paste0("*", ordem$titulo[ordem$funcao == funcao], "*"), corpo)
})), unlist(lapply(seq_len(nrow(tasks)), function(i){
  linhas <- readLines(file.path(tasksDir, tasks$task[i], paste0(tasks$funcao[i], ".qmd")), encoding = "UTF-8")
  fimYaml <- which(linhas == "---")[2L]
  corpo <- linhas[(fimYaml + 1L):length(linhas)]
  corpo <- corpo[!grepl("^# .*\\{\\.unnumbered\\}$", corpo)]
  corpo <- sub("^## ", "### ", corpo)
  corpo <- corpo[!grepl("^\\[!\\[", corpo)]
  corpo <- gsub("\\]\\(([A-Za-z0-9_.]+)\\.qmd\\)", "](#fn-\\1)", corpo)
  # Imagens das paginas (diagramas do flow) ficam na pasta figures da task
  corpo <- gsub("](figures/", paste0("](", tasksDir, "/", tasks$task[i], "/figures/"), corpo, fixed = TRUE)
  c("", paste0("## ", tasks$funcao[i], " (", tasks$task[i], ") {#fn-", tasks$task[i], "-", tasks$funcao[i], " .unnumbered}"), "",
    paste0("*", tasks$titulo[i], "*"), corpo)
})))
writeLines(enc2utf8(pdf), "_referencia-pdf.qmd", useBytes = TRUE)

# Paginas HTML sem numero de capitulo: o titulo YAML vira cabecalho {.unnumbered}
# (o Quarto numera todo capitulo com titulo no YAML; a referencia nao deve ser numerada)
DesnumerarPagina <- function(arquivo){
  linhas <- readLines(arquivo, encoding = "UTF-8")
  fimYaml <- which(linhas == "---")[2L]
  posTitulo <- grep('^title: "', linhas[seq_len(fimYaml)])
  if(length(posTitulo) == 0L) return(invisible(FALSE))
  titulo <- sub('^title: "(.*)"$', "\\1", linhas[posTitulo])
  linhas <- append(linhas[-posTitulo], c("", paste0("# ", titulo, " {.unnumbered}")), after = fimYaml - 1L)
  writeLines(enc2utf8(linhas), arquivo, useBytes = TRUE)
  invisible(TRUE)
}
invisible(lapply(
  c(file.path(funcoesDir, paste0(ordem$funcao, ".qmd")),
    list.files(tasksDir, pattern = "\\.qmd$", recursive = TRUE, full.names = TRUE)),
  DesnumerarPagina
))

message("Referência de funções atualizada: ", nrow(ordem), " funções em ", length(etapas), " etapas.")
