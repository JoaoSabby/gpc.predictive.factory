#' @title Renderizar Cabeçalhos roxygen2 em Páginas Quarto
#'
#' @usage
#' RenderRoxygenToQuarto(
#'   listFunctions = list.files("Funcoes", pattern = "\\.R$", full.names = TRUE),
#'   pathOutputQmd = file.path("docs", "help_functions"),
#'   dependencyFiles = character(0L),
#'   badgeFiles = character(0L)
#' )
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Lê o cabeçalho roxygen2 de cada arquivo de função informado, converte o conteúdo para
#' Markdown do Quarto e grava uma página `.qmd` por função, com o nome da função definida
#' no arquivo, além de um índice `index.qmd` agrupado por família. A função também audita
#' os cabeçalhos e emite avisos quando encontra divergências entre a documentação e o
#' código.
#'
#' @details
#' O projeto não é estruturado como pacote R. Por esse motivo, a função não utiliza
#' `roxygen2::roxygenise()` nem gera arquivos `.Rd`. A leitura de cada arquivo é feita por
#' `roxygen2::parse_file()` com `env = NULL`, modo em que apenas os comentários `#'` são
#' interpretados e nenhum código é avaliado.
#'
#' A função não é chamada pelo pipeline e, por isso, fica em `Sources/`, com as funções
#' auxiliares de leitura, conversão e auditoria (`GetDefinition()`, `ReplaceRdMacro()`,
#' `ConvertRdToMarkdown()` e outras) definidas no nível do arquivo, depois dela. O script
#' `scripts/funcoes.R` do repositório do guia carrega o arquivo inteiro.
#'
#' ::: {.callout-note}
#' <i class="fa-solid fa-shield-halved"></i> **Execução Segura:**
#' Nenhuma função documentada é carregada ou executada. O nome e os argumentos de cada
#' função são obtidos por `parse()`, que apenas constrói a árvore sintática do arquivo.
#' :::
#'
#' O processamento segue as etapas:
#'
#' #. leitura da primeira atribuição de primeiro nível de cada arquivo, que define o nome
#'    da página; quando não há atribuição, é usado o nome do arquivo;
#' #. leitura dos blocos roxygen2 e das famílias declaradas em `family`;
#' #. auditoria e conversão do primeiro bloco de cada arquivo em página `.qmd`;
#' #. gravação do índice `index.qmd`, com uma tabela por família.
#'
#' Cada página começa com um cabeçalho YAML, em que `title` é o nome da função e
#' `subtitle` é a tag `title` do roxygen2. As tags são mapeadas para as seções:
#'
#' +-----------------------+----------------------------------------------------+
#' | Tag roxygen2          | Seção da página                                    |
#' +=======================+====================================================+
#' | `usage`               | Uso, em bloco de código R                          |
#' +-----------------------+----------------------------------------------------+
#' | `description`         | Descrição                                          |
#' +-----------------------+----------------------------------------------------+
#' | `param`               | Parâmetros, em tabela                              |
#' +-----------------------+----------------------------------------------------+
#' | `details`             | Detalhes                                           |
#' +-----------------------+----------------------------------------------------+
#' | `section`             | Uma seção por ocorrência, com o título da tag      |
#' +-----------------------+----------------------------------------------------+
#' | `return` ou `returns` | Retorno                                            |
#' +-----------------------+----------------------------------------------------+
#' | `examples`            | Exemplos, em bloco de código R não executado       |
#' +-----------------------+----------------------------------------------------+
#' | `family`              | Família, com links para as demais funções do grupo |
#' +-----------------------+----------------------------------------------------+
#' | `seealso`             | Ver também, em lista com links                     |
#' +-----------------------+----------------------------------------------------+
#' | `references`          | Referências                                        |
#' +-----------------------+----------------------------------------------------+
#'
#' As marcações Rd são convertidas com tratamento de chaves aninhadas:
#'
#' +------------------------+---------------------------------------------------------+
#' | Marcação Rd            | Resultado no Quarto                                     |
#' +========================+=========================================================+
#' | `eqn`                  | Fórmula em linha, entre `$`                             |
#' +------------------------+---------------------------------------------------------+
#' | `deqn`                 | Fórmula em bloco, entre `$$`                            |
#' +------------------------+---------------------------------------------------------+
#' | `link` com pacote      | Referência no formato `pacote::funcao`                  |
#' +------------------------+---------------------------------------------------------+
#' | `link` sem pacote      | Link para a página `.qmd` da função, quando documentada |
#' +------------------------+---------------------------------------------------------+
#' | `code`                 | Código em linha                                         |
#' +------------------------+---------------------------------------------------------+
#' | `href` e `url`         | Link Markdown                                           |
#' +------------------------+---------------------------------------------------------+
#' | `emph` e `strong`      | Itálico e negrito                                       |
#' +------------------------+---------------------------------------------------------+
#' | `dontrun` e `donttest` | Removidas, preservando o código interno                 |
#' +------------------------+---------------------------------------------------------+
#'
#' O selo `lifecycle::badge("estagio")` escrito como código R inline vira imagem com
#' link para a descrição do estágio, com texto alternativo "Ciclo de vida: <Estágio>"
#' para leitores de tela e sem legenda de figura; o `.svg` é copiado do pacote lifecycle
#' para a subpasta `figures`. Sem o pacote, o selo vira o nome do estágio em negrito.
#' Callouts, ícones,
#' tabelas em grade, listas `#.` e fórmulas `$...$` já estão em sintaxe do Quarto e são
#' copiados sem alteração.
#'
#' As seções Estrutura da Função e Funções Chamadas declaram os diagramas do pacote
#' \pkg{flow} como código R inline, `flow_embed(flow_view(...), "nome")` e
#' `flow_embed(flow_view_deps(...), "nome")`. Esse código é executado por
#' `RenderFlowDiagram()`: o \pkg{flow} grava o diagrama do \pkg{nomnoml} em HTML, o
#' navegador sem interface do \pkg{chromote} desenha o canvas e a imagem é exportada em
#' PNG para `figures/<nome>.png`, na resolução natural do desenho. A imagem só é refeita
#' quando o arquivo da função é mais recente. As funções são carregadas com
#' `keep.source = TRUE`, para que os comentários `##` virem os títulos dos blocos de
#' Estrutura da Função; `dependencyFiles` acrescenta as funções chamadas de outras pastas
#' (como `gpc.gerais`) ao diagrama de Funções Chamadas.
#'
#' ::: {.callout-warning}
#' <i class="fa-solid fa-triangle-exclamation"></i> **Seções Omitidas:**
#' Sem os pacotes \pkg{flow} e \pkg{chromote}, as seções de diagramas são omitidas. Os
#' demais códigos R inline não são avaliados, e as tags `export`, `importFrom` e `eval`
#' são ignoradas, pois dependem da compilação de um pacote.
#' :::
#'
#' ::: {.callout-important}
#' <i class="fa-solid fa-circle-exclamation"></i> **Interrupções e Codificação:**
#' A execução é interrompida com erro quando `listFunctions` está vazio, quando algum
#' arquivo não existe, quando um arquivo tem erro de sintaxe R ou quando uma marcação Rd
#' tem chave sem fechamento. A leitura e a gravação assumem UTF-8; em Linux, a sessão deve
#' usar um locale UTF-8.
#' :::
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(RenderRoxygenToQuarto, prefix = "##", code = FALSE,
#'   narrow = TRUE), "RenderRoxygenToQuarto_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(RenderRoxygenToQuarto, max_depth = 2,
#'   show_imports = "packages", lines = FALSE), "RenderRoxygenToQuarto_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto, em estágio homologado.
#'
#' @section Auditoria dos Cabeçalhos:
#' A função emite um aviso (`warning`), sem interromper o processamento, quando:
#'
#' - faltam as tags `title`, `usage`, `description`, `details`, `return` ou `examples`;
#' - alguma linha do bloco roxygen2 excede 90 caracteres;
#' - o nome do arquivo difere do nome da função definida;
#' - existe argumento da função sem `param` ou `param` sem argumento correspondente; a
#'   verificação é omitida quando o objeto definido não é uma `function`;
#' - o arquivo não contém cabeçalho roxygen2, caso em que nenhuma página é gerada.
#'
#' @section Efeitos Colaterais:
#' - grava uma página `.qmd` por função e o índice `index.qmd` em `pathOutputQmd`,
#'   sobrescrevendo arquivos existentes com o mesmo nome;
#' - cria `pathOutputQmd` e a subpasta `figures` quando não existem;
#' - copia os selos de ciclo de vida usados do pacote lifecycle para `figures`;
#' - grava os diagramas do \pkg{flow} em `figures` e abre uma sessão do navegador sem
#'   interface (\pkg{chromote}), encerrada ao final;
#' - emite mensagens (`message`) e avisos (`warning`) no console.
#'
#' Nenhum arquivo de `listFunctions` é alterado, e nenhuma conexão de rede é aberta.
#'
#' @section Complexidade Computacional:
#' Sendo \eqn{n} o número de arquivos, \eqn{L_i} o número de caracteres do arquivo \eqn{i}
#' e \eqn{k_i} o número de marcações Rd do seu cabeçalho, o custo total é:
#' \deqn{T(n) = O\left(\sum_{i=1}^{n} L_i \, (1 + k_i)\right)}
#' O fator \eqn{k_i} decorre da conversão das marcações, que percorre o texto da tag
#' novamente a cada substituição.
#'
#' @param listFunctions Vetor de caracteres ou lista com os caminhos dos arquivos `.R` a
#'   documentar. Caminhos repetidos são considerados uma vez, e as páginas são geradas em
#'   ordem alfabética de caminho (padrão: todos os arquivos `.R` da pasta `Funcoes`).
#' @param pathOutputQmd Vetor de caracteres de comprimento 1 com a pasta de destino das
#'   páginas `.qmd`. A pasta é criada recursivamente quando não existe (padrão:
#'   `file.path("docs", "help_functions")`).
#' @param dependencyFiles Vetor de caracteres com arquivos `.R` de funções chamadas que
#'   não são documentadas, carregados apenas para os diagramas (padrão: nenhum).
#' @param badgeFiles Vetor de caracteres com selos SVG de estágios próprios do projeto,
#'   nomeados `lifecycle-<estagio>.svg`, como `homologado`; têm precedência sobre os selos
#'   do pacote \pkg{lifecycle} e apontam para a seção de versionamento do livro (padrão:
#'   nenhum).
#'
#' @returns Retorna invisivelmente (`invisible`) um vetor de caracteres com os caminhos
#'   dos arquivos gerados: uma página `.qmd` por arquivo com cabeçalho roxygen2, seguida
#'   do índice `index.qmd`, que é sempre gerado. Os arquivos `.svg` copiados não fazem
#'   parte do vetor retornado.
#'
#' @family Documentação
#'
#' @seealso \code{\link[roxygen2]{parse_file}}, \code{\link[base]{parse}},
#'   \code{\link[lifecycle]{badge}}, \code{\link[tools]{file_path_sans_ext}}
#'
#' @references
#' Knuth, D. E. (1984). Literate Programming. The Computer Journal, 27(2), 97-111.
#' \url{https://doi.org/10.1093/comjnl/27.2.97}
#'
#' Wickham, H., Danenberg, P., Csárdi, G., & Eugster, M. roxygen2: In-Line Documentation
#' for R.
#' \url{https://roxygen2.r-lib.org/}
#'
#' R Core Team. Writing R Extensions: Writing R documentation files.
#' \url{https://cran.r-project.org/doc/manuals/r-release/R-exts.html}
#'
#' Quarto: Markdown Basics, Callout Blocks e Document Options.
#' \url{https://quarto.org/docs/authoring/markdown-basics.html}
#'
#' Pandoc User's Guide: Tables e Ordered Lists.
#' \url{https://pandoc.org/MANUAL.html}
#'
#' Henry, L., & Wickham, H. lifecycle: Lifecycle stages.
#' \url{https://lifecycle.r-lib.org/articles/stages.html}
#'
#' @examples
#' \dontrun{
#' # A partir da raiz do projeto predictive.factory
#' source(file.path("Sources", "RenderRoxygenToQuarto.R"))
#'
#' qmdFiles <- RenderRoxygenToQuarto(
#'   listFunctions = list.files("Funcoes", pattern = "\\.R$", full.names = TRUE),
#'   pathOutputQmd = file.path("docs", "help_functions")
#' )
#' }
#'
#' @importFrom chromote ChromoteSession
#' @importFrom jsonlite base64_dec
#' @importFrom roxygen2 parse_file
#' @importFrom tools file_path_sans_ext
#' @importFrom utils capture.output
#'
#' @export
RenderRoxygenToQuarto <- function(
    listFunctions = list.files("Funcoes", pattern = "\\.R$", full.names = TRUE),
    pathOutputQmd = file.path("docs", "help_functions"),
    dependencyFiles = character(0L),
    badgeFiles = character(0L)
){

  ## Validacao dos arquivos de funcoes
  # Normaliza a lista recebida em vetor de caminhos unicos e ordenados
  listFunctions <- sort(unique(as.character(unlist(listFunctions))))

  # Interrompe quando nenhum arquivo foi informado
  if(length(listFunctions) == 0L){
    stop("Nenhum arquivo de função informado em listFunctions")
  }

  # Interrompe quando algum arquivo informado nao existe
  missingFiles <- listFunctions[!file.exists(listFunctions)]
  if(length(missingFiles) > 0L){
    stop("Arquivos de funções não encontrados: ", paste(missingFiles, collapse = ", "))
  }

  ## Preparacao da pasta de saida
  # Cria a pasta de saida quando ela ainda nao existe
  dir.create(pathOutputQmd, recursive = TRUE, showWarnings = FALSE)

  # Pasta dos selos de ciclo de vida e disponibilidade do pacote lifecycle
  figuresDir <- file.path(pathOutputQmd, "figures")
  hasLifecycle <- requireNamespace("lifecycle", quietly = TRUE)

  # Selos de estagios proprios do projeto (como lifecycle-homologado.svg), copiados para
  # figures; tem precedencia sobre os selos do pacote lifecycle
  if(length(badgeFiles) > 0L){
    dir.create(figuresDir, recursive = TRUE, showWarnings = FALSE)
    file.copy(badgeFiles, figuresDir, overwrite = TRUE)
  }

  ## Ambiente dos diagramas do flow
  # Os diagramas exigem os pacotes flow (desenho) e chromote (navegador sem interface)
  hasFlow <- requireNamespace("flow", quietly = TRUE) &&
    requireNamespace("chromote", quietly = TRUE)

  # Carrega as funcoes do projeto e as dependencias com o codigo-fonte preservado
  # (keep.source), para que os comentarios ## virem os titulos dos blocos do diagrama
  diagramEnv <- new.env(parent = globalenv())
  chromeSession <- NULL
  if(hasFlow){
    invisible(lapply(c(dependencyFiles, listFunctions), function(sourceFile){
      try(sys.source(sourceFile, envir = diagramEnv, keep.source = TRUE), silent = TRUE)
    }))

    # Sessao unica do navegador para todos os diagramas, encerrada ao final; o desenho
    # em canvas (flow.svg = FALSE) mede o texto com a fonte real e evita sobreposicoes
    chromeSession <- chromote::ChromoteSession$new()
    oldOptions <- options(flow.svg = FALSE)
    on.exit({
      try(chromeSession$close(), silent = TRUE)
      options(oldOptions)
    }, add = TRUE)
  } else {
    message("Pacotes flow e chromote ausentes: as seções de diagramas são omitidas.")
  }

  # Tags exigidas pelo padrao de documentacao do projeto
  requiredTags <- c("title", "usage", "description", "details", "return", "examples")

  # Largura maxima das linhas do bloco roxygen2
  maxLineWidth <- 90L

  ## Leitura das definicoes e dos cabecalhos
  # Nome definido em cada arquivo; arquivos sem definicao usam o nome do arquivo
  definitions <- lapply(listFunctions, GetDefinition)
  functionNames <- vapply(seq_along(listFunctions), function(i){
    if(is.null(definitions[[i]])){
      return(tools::file_path_sans_ext(basename(listFunctions[i])))
    }
    definitions[[i]]$name
  }, character(1L))

  # Nomes das funcoes documentadas, usados para criar links entre as paginas
  projectFunctions <- functionNames

  # Le apenas os comentarios roxygen2 de cada arquivo, sem avaliar codigo
  roxygenFiles <- lapply(listFunctions, roxygen2::parse_file, env = NULL)

  # Familia declarada em cada cabecalho, usada no indice e nas paginas
  functionFamilies <- vapply(roxygenFiles, function(roxygenBlocks){
    if(length(roxygenBlocks) == 0L) return(NA_character_)
    familyValue <- unlist(GetTagValues(roxygenBlocks[[1L]]$tags, "family"))
    if(length(familyValue) == 0L) NA_character_ else trimws(familyValue[1L])
  }, character(1L))

  ## Geracao de uma pagina Quarto por funcao
  # Gera a pagina de cada arquivo e descarta os arquivos sem cabecalho; retorna NULL
  # quando o arquivo nao tem cabecalho, ou o caminho gravado, o titulo e a familia
  renderedFiles <- lapply(seq_along(listFunctions), function(fileIndex){

    # Arquivo, nome da funcao, definicao e blocos roxygen2 ja lidos
    functionFile <- listFunctions[fileIndex]
    functionName <- functionNames[fileIndex]
    functionDefinition <- definitions[[fileIndex]]
    roxygenBlocks <- roxygenFiles[[fileIndex]]

    # Arquivos sem cabecalho sao informados e ignorados
    if(length(roxygenBlocks) == 0L){
      WarnHeader(functionName, "arquivo sem cabeçalho roxygen2")
      return(NULL)
    }

    # Auditoria: nome do arquivo diferente do nome da funcao definida
    fileBaseName <- tools::file_path_sans_ext(basename(functionFile))
    if(!identical(fileBaseName, functionName)){
      WarnHeader(functionName, "definida no arquivo ", basename(functionFile),
                 ", com nome diferente da função")
    }

    # Usa o primeiro bloco, que documenta a funcao do arquivo
    roxygenTags <- roxygenBlocks[[1L]]$tags
    tagNames <- vapply(roxygenTags, function(tag) tag$tag, character(1L))
    tagNames[tagNames == "returns"] <- "return"

    # Auditoria: tags obrigatorias ausentes
    missingTags <- setdiff(requiredTags, tagNames)
    if(length(missingTags) > 0L){
      WarnHeader(functionName, "tags ausentes: ", paste(missingTags, collapse = ", "))
    }

    # Auditoria: linhas do bloco roxygen2 acima da largura maxima
    fileLines <- readLines(functionFile, encoding = "UTF-8", warn = FALSE)
    longLines <- which(startsWith(fileLines, "#'") & nchar(fileLines) > maxLineWidth)
    if(length(longLines) > 0L){
      WarnHeader(functionName, "linhas acima de ", maxLineWidth, " caracteres: ",
                 paste(longLines, collapse = ", "))
    }

    # Extrai cada tag usada no padrao do projeto
    tagTitle       <- unlist(GetTagValues(roxygenTags, "title"))
    tagUsage       <- unlist(GetTagValues(roxygenTags, "usage"))
    tagDescription <- unlist(GetTagValues(roxygenTags, "description"))
    tagParams      <- GetTagValues(roxygenTags, "param")
    tagDetails     <- unlist(GetTagValues(roxygenTags, "details"))
    tagSections    <- unlist(GetTagValues(roxygenTags, "section"))
    tagReturn      <- unlist(GetTagValues(roxygenTags, c("return", "returns")))
    tagExamples    <- unlist(GetTagValues(roxygenTags, "examples"))
    tagSeeAlso     <- unlist(GetTagValues(roxygenTags, "seealso"))
    tagReferences  <- unlist(GetTagValues(roxygenTags, "references"))

    # Auditoria: correspondencia entre param e argumentos reais da funcao. Objetos
    # que nao sao funcoes escritas no arquivo, como um metric_set, nao sao auditados.
    paramNames <- vapply(tagParams, function(param) param$name, character(1L))
    if(is.null(functionDefinition)){
      WarnHeader(functionName, "nenhuma definição encontrada no arquivo ", functionFile)
    } else if(functionDefinition$isFunction){
      functionArguments <- functionDefinition$arguments
      undocumentedArguments <- setdiff(functionArguments, paramNames)
      unknownParams <- setdiff(paramNames, functionArguments)
      if(length(undocumentedArguments) > 0L){
        WarnHeader(functionName, "argumentos sem @param: ",
                   paste(undocumentedArguments, collapse = ", "))
      }
      if(length(unknownParams) > 0L){
        WarnHeader(functionName, "@param sem argumento correspondente: ",
                   paste(unknownParams, collapse = ", "))
      }
    }

    # Cabecalho YAML do Quarto com o nome da funcao e o titulo do roxygen2
    pageTitle <- if(length(tagTitle) > 0L) ConvertRdToMarkdown(tagTitle, projectFunctions, figuresDir, hasLifecycle) else ""
    qmdLines <- c("---", paste0("title: ", QuoteYaml(functionName)))
    if(pageTitle != ""){
      qmdLines <- c(qmdLines, paste0("subtitle: ", QuoteYaml(pageTitle)))
    }
    qmdLines <- c(qmdLines, "---", "")

    # Forma de uso, mantida como bloco de codigo R
    if(length(tagUsage) > 0L){
      qmdLines <- c(qmdLines, "## Uso", "", "```r", trimws(tagUsage), "```", "")
    }

    # Descricao geral da funcao
    if(length(tagDescription) > 0L){
      qmdLines <- c(qmdLines, "## Descrição", "",
                    ConvertRdToMarkdown(tagDescription, projectFunctions, figuresDir, hasLifecycle), "")
    }

    # Parametros em tabela; quebras de linha e barras sao ajustadas para a celula
    if(length(tagParams) > 0L){
      qmdLines <- c(qmdLines, "## Parâmetros", "",
                    "| Parâmetro | Descrição |", "|---|---|")
      paramLines <- vapply(tagParams, function(param){
        paramText <- ConvertRdToMarkdown(param$description, projectFunctions, figuresDir, hasLifecycle)
        paramText <- gsub("\\s*\n\\s*", " ", paramText)
        paramText <- gsub("|", "\\|", paramText, fixed = TRUE)
        paste0("| `", param$name, "` | ", paramText, " |")
      }, character(1L))
      qmdLines <- c(qmdLines, paramLines, "")
    }

    # Detalhes de funcionamento
    if(length(tagDetails) > 0L){
      qmdLines <- c(qmdLines, "## Detalhes", "", ConvertRdToMarkdown(tagDetails, projectFunctions, figuresDir, hasLifecycle), "")
    }

    # Secoes livres; a primeira linha e o titulo e o restante e o conteudo
    sectionLines <- unlist(lapply(tagSections, function(tagSection){
      sectionTitle <- sub(":?\\s*$", "", sub("\n.*$", "", tagSection))
      sectionText <- if(grepl("\n", tagSection)) sub("^[^\n]*\n", "", tagSection) else ""
      sectionText <- trimws(ConvertLifecycleBadge(sectionText, figuresDir, hasLifecycle))

      # Diagramas do flow: o codigo inline e executado e a imagem gerada e inserida
      if(grepl("^`r\\s+flow_embed\\(", sectionText)){
        diagramMarkdown <- RenderFlowDiagram(sectionText, diagramEnv, figuresDir,
                                             functionFile, chromeSession)
        if(is.null(diagramMarkdown)) return(character(0L))
        return(c(paste0("## ", sectionTitle), "", diagramMarkdown, ""))
      }

      # Demais codigos R inline nao sao avaliados; secoes vazias sao omitidas
      if(grepl("^`r ", sectionText) || sectionText == ""){
        return(character(0L))
      }
      c(paste0("## ", sectionTitle), "", ConvertRdToMarkdown(sectionText, projectFunctions, figuresDir, hasLifecycle), "")
    }))
    qmdLines <- c(qmdLines, sectionLines)

    # Objeto retornado; remove o recuo das linhas de continuacao da tag
    if(length(tagReturn) > 0L){
      returnText <- gsub("\n[ \t]+", "\n", ConvertRdToMarkdown(tagReturn, projectFunctions, figuresDir, hasLifecycle))
      qmdLines <- c(qmdLines, "## Retorno", "", returnText, "")
    }

    # Exemplos, sem os involucros dontrun e donttest, sem execucao pelo Quarto
    if(length(tagExamples) > 0L){
      qmdLines <- c(qmdLines, "## Exemplos", "", "```r",
                    ConvertExamples(tagExamples), "```", "")
    }

    # Familia: links para as demais funcoes do mesmo grupo
    functionFamily <- functionFamilies[fileIndex]
    if(!is.na(functionFamily)){
      familyMembers <- setdiff(functionNames[functionFamilies %in% functionFamily],
                               functionName)
      qmdLines <- c(qmdLines, "## Família", "", paste0("**", functionFamily, "**"), "")
      if(length(familyMembers) > 0L){
        qmdLines <- c(qmdLines,
                      paste0("- [", familyMembers, "](", familyMembers, ".qmd)"), "")
      }
    }

    # Ver tambem: um item por referencia; nomes simples do projeto viram links
    if(length(tagSeeAlso) > 0L){
      seeAlsoItems <- ConvertRdToMarkdown(tagSeeAlso, projectFunctions, figuresDir, hasLifecycle) |>
        strsplit("[,\n]") |>
        unlist() |>
        trimws()
      seeAlsoItems <- seeAlsoItems[seeAlsoItems != ""]
      seeAlsoItems <- ifelse(
        test = seeAlsoItems %in% projectFunctions,
        yes = paste0("[", seeAlsoItems, "](", seeAlsoItems, ".qmd)"),
        no = ifelse(grepl("^[[:alnum:]._:]+$", seeAlsoItems),
                    paste0("`", seeAlsoItems, "`"),
                    seeAlsoItems)
      )
      qmdLines <- c(qmdLines, "## Ver também", "", paste0("- ", seeAlsoItems), "")
    }

    # Referencias bibliograficas, separadas por linha em branco no cabecalho
    if(length(tagReferences) > 0L){
      qmdLines <- c(qmdLines, "## Referências", "",
                    ConvertRdToMarkdown(tagReferences, projectFunctions, figuresDir, hasLifecycle), "")
    }

    # Rodape indicando a origem, para que a pagina nao seja editada a mao
    qmdLines <- c(qmdLines, "---", "",
                  paste0("*Gerado a partir de `", basename(functionFile), "` em ",
                         stringi::stri_datetime_format(Sys.time(), "dd/MM/yyyy"),
                         ". Para alterar, edite o cabeçalho roxygen2 do arquivo",
                         " de origem.*"))

    # Grava a pagina Quarto em UTF-8, com o nome da funcao
    qmdFile <- file.path(pathOutputQmd, paste0(functionName, ".qmd"))
    writeLines(enc2utf8(qmdLines), qmdFile, useBytes = TRUE)
    message("Gerado: ", qmdFile)

    # Devolve o arquivo gravado e os dados usados no indice
    return(list(qmdFile = qmdFile, name = functionName, title = pageTitle,
                family = functionFamily))
  }) |>
    Filter(f = Negate(is.null))

  ## Gravacao do indice e retorno dos caminhos
  # Tabela de funcoes agrupada por familia; funcoes sem familia ficam ao final
  qmdFiles <- vapply(renderedFiles, function(rendered) rendered$qmdFile, character(1L))
  indexFamilies <- vapply(renderedFiles, function(rendered){
    if(is.na(rendered$family)) "Sem família" else rendered$family
  }, character(1L))
  familyOrder <- c(setdiff(sort(unique(indexFamilies)), "Sem família"),
                   intersect("Sem família", indexFamilies))
  indexLines <- c("---", paste0("title: ", QuoteYaml("Funções do predictive.factory")),
                  "---", "")
  indexLines <- c(indexLines, unlist(lapply(familyOrder, function(familyName){
    familyRows <- renderedFiles[indexFamilies == familyName]
    c(paste0("## ", familyName), "",
      "| Função | Título |", "|---|---|",
      vapply(familyRows, function(rendered){
        paste0("| [", rendered$name, "](", rendered$name, ".qmd) | ",
               rendered$title, " |")
      }, character(1L)), "")
  })))

  # Grava o indice da documentacao
  indexFile <- file.path(pathOutputQmd, "index.qmd")
  writeLines(enc2utf8(indexLines), indexFile, useBytes = TRUE)
  message("Gerado: ", indexFile)

  # Retorna os caminhos gerados sem imprimir no console
  return(invisible(c(qmdFiles, indexFile)))
}

#### Funcoes auxiliares ####
# Funcoes de leitura, conversao e auditoria usadas por RenderRoxygenToQuarto(); ficam
# no nivel do script para que nenhuma funcao nomeada seja definida dentro de outra

# Le a definicao de primeiro nivel do arquivo, sem executar o codigo. Retorna o
# nome do objeto definido e, quando o objeto e uma funcao, os seus argumentos.
GetDefinition <- function(functionFile){
  fileExpressions <- parse(functionFile, keep.source = FALSE, encoding = "UTF-8")
  # Primeira atribuicao de primeiro nivel do arquivo
  fileExpression <- Find(function(expressao){
    is.call(expressao) &&
      as.character(expressao[[1L]])[1L] %in% c("<-", "=") &&
      is.name(expressao[[2L]])
  }, as.list(fileExpressions))
  if(is.null(fileExpression)) return(NULL)
  objectValue <- fileExpression[[3L]]
  isFunction <- is.call(objectValue) &&
    identical(objectValue[[1L]], as.name("function"))
  return(list(
    name = as.character(fileExpression[[2L]]),
    isFunction = isFunction,
    arguments = if(isFunction) names(objectValue[[2L]]) else character(0L)
  ))
}

# Retorna os valores de todas as ocorrencias de uma ou mais tags
GetTagValues <- function(tags, tagName){
  selectedTags <- Filter(function(tag) tag$tag %in% tagName, tags)
  lapply(selectedTags, function(tag) tag$val)
}

# Localiza a chave que fecha a chave aberta em openPos, respeitando aninhamento
FindClosingBrace <- function(textChars, openPos){
  # Profundidade acumulada a partir da chave aberta; a primeira volta a zero fecha
  trecho <- textChars[seq(openPos, length(textChars))]
  braceDepth <- cumsum((trecho == "{") - (trecho == "}"))
  fechamento <- which(braceDepth == 0L)[1L]
  if(is.na(fechamento)) stop("Chave sem fechamento em marcação Rd")
  return(openPos + fechamento - 1L)
}

# Substitui todas as ocorrencias de uma macro Rd pelo texto do formatador.
# O formatador recebe os argumentos entre chaves e a opcao entre colchetes.
ReplaceRdMacro <- function(text, macroName, nArgs, Formatter){
  macroPattern <- paste0("\\\\", macroName, "(\\[[^]]*\\])?\\{")
  repeat{
    macroMatch <- regexpr(macroPattern, text)
    if(macroMatch == -1L) break

    # Opcao entre colchetes, como o pacote em link[pacote]
    matchText <- regmatches(text, macroMatch)
    macroOption <- sub("^[^[]*\\[?([^]]*)\\]?\\{$", "\\1", matchText)
    if(!grepl("[", matchText, fixed = TRUE)) macroOption <- ""

    # Le os argumentos entre chaves, um apos o outro
    textChars <- strsplit(text, "")[[1L]]
    leitura <- Reduce(
      f = function(estado, argIndex){
        closePos <- FindClosingBrace(textChars, estado$openPos)
        argChars <- textChars[seq_len(closePos - estado$openPos - 1L) + estado$openPos]
        list(
          macroArgs = c(estado$macroArgs, paste(argChars, collapse = "")),
          openPos = closePos + 1L,
          endPos = closePos
        )
      },
      x = seq_len(nArgs),
      init = list(
        macroArgs = character(0L),
        openPos = macroMatch + attr(macroMatch, "match.length") - 1L,
        endPos = NA_integer_
      )
    )
    macroArgs <- leitura$macroArgs
    endPos <- leitura$endPos

    # Monta o texto com a macro substituida
    text <- paste0(substr(text, 1L, macroMatch - 1L),
                   Formatter(macroArgs, macroOption),
                   substr(text, endPos + 1L, nchar(text)))
  }
  return(text)
}

# Executa o diagrama do flow declarado como `r flow_embed(flow_view(...), "nome")` e
# grava a imagem PNG em figuresDir, com a resolucao natural do canvas desenhado pelo
# nomnoml. A imagem so e refeita quando o arquivo da funcao e mais recente. Retorna o
# Markdown da imagem ou NULL quando o diagrama nao pode ser gerado.
RenderFlowDiagram <- function(sectionText, diagramEnv, figuresDir, functionFile, chromeSession){

  # Sem navegador disponivel, a secao e omitida
  if(is.null(chromeSession)) return(NULL)

  # Expressao flow_embed(chamada, "nome"), sem as marcas do codigo inline
  embedText <- sub("`\\s*$", "", sub("^`r\\s+", "", sectionText))
  embedCall <- tryCatch(str2lang(embedText), error = function(e) NULL)
  if(is.null(embedCall) || !identical(embedCall[[1L]], as.name("flow_embed"))){
    return(NULL)
  }

  # Chamada do diagrama (flow_view ou flow_view_deps) e arquivo de destino
  diagramCall <- embedCall[[2L]]
  diagramName <- as.character(embedCall[[3L]])
  pngFile <- file.path(figuresDir, paste0(diagramName, ".png"))

  # Gera a imagem quando ausente ou mais antiga que o arquivo da funcao
  if(!file.exists(pngFile) || file.mtime(pngFile) < file.mtime(functionFile)){

    # O flow grava o diagrama em HTML (canvas do nomnoml)
    htmlFile <- tempfile("flow_", fileext = ".html")
    on.exit(unlink(htmlFile), add = TRUE)
    diagramCall$out <- htmlFile
    diagramCall[[1L]] <- call("::", as.name("flow"), diagramCall[[1L]])
    # O flow imprime as funcoes anonimas encontradas; a saida e descartada
    diagramOk <- tryCatch({
      invisible(utils::capture.output(suppressMessages(eval(diagramCall, envir = diagramEnv))))
      TRUE
    }, error = function(e){
      WarnHeader(diagramName, "diagrama não gerado: ", conditionMessage(e))
      FALSE
    })
    if(!diagramOk) return(NULL)

    # Abre o HTML no navegador e aguarda o carregamento e o desenho do canvas
    loadEvent <- chromeSession$Page$loadEventFired(wait_ = FALSE)
    chromeSession$Page$navigate(paste0("file://", normalizePath(htmlFile)), wait_ = FALSE)
    chromeSession$wait_for(loadEvent)
    Sys.sleep(0.5)

    # Exporta o canvas em PNG (data URL em base64), na resolucao natural do desenho
    dataUrl <- chromeSession$Runtime$evaluate(paste0(
      "(function(){const c = document.querySelector('canvas');",
      "return c ? c.toDataURL('image/png') : '';})()"
    ))$result$value
    if(is.null(dataUrl) || !nzchar(dataUrl)){
      WarnHeader(diagramName, "canvas do diagrama não encontrado")
      return(NULL)
    }

    # Grava a imagem decodificada
    dir.create(figuresDir, recursive = TRUE, showWarnings = FALSE)
    writeBin(jsonlite::base64_dec(sub("^data:image/png;base64,", "", dataUrl)), pngFile)
  }

  # Imagem com texto alternativo; o lightbox do livro permite ampliar
  return(paste0("![](figures/", basename(pngFile), "){fig-alt=\"Diagrama ", diagramName, "\"}"))
}

# Converte `r lifecycle::badge("estagio")` em imagem com link para o estagio.
# O svg e copiado do pacote lifecycle para a subpasta figures da saida.
ConvertLifecycleBadge <- function(text, figuresDir, hasLifecycle){
  badgePattern <- "`r\\s+(lifecycle::)?badge\\(\\s*[\"']([a-z-]+)[\"']\\s*\\)`"
  repeat{
    badgeMatch <- regexpr(badgePattern, text, perl = TRUE)
    if(badgeMatch == -1L) break

    # Estagio informado e nome exibido, como experimental e Experimental
    badgeText <- regmatches(text, badgeMatch)
    lifecycleStage <- sub(badgePattern, "\\2", badgeText, perl = TRUE)
    stageLabel <- paste0(toupper(substr(lifecycleStage, 1L, 1L)),
                         substr(lifecycleStage, 2L, nchar(lifecycleStage)))
    badgeFile <- paste0("lifecycle-", lifecycleStage, ".svg")
    badgeLocal <- file.path(figuresDir, badgeFile)
    badgeSource <- if(hasLifecycle){
      system.file("help", "figures", badgeFile, package = "lifecycle")
    } else ""

    # Estagio proprio do projeto: selo ja copiado para figures e link para a secao do
    # livro que define o estagio, pois o pacote lifecycle nao o descreve
    if(badgeSource == "" && file.exists(badgeLocal)){
      badgeMarkdown <- paste0(
        "[![](figures/", badgeFile, ")",
        "{fig-alt=\"Ciclo de vida: ", stageLabel, "\"}]",
        "(/fundamentos/padroes-normas-conceitos.qmd#sec-versionamento)"
      )
      regmatches(text, badgeMatch) <- badgeMarkdown
      next
    }

    # Com o svg disponivel, gera imagem com link e texto alternativo; sem ele, texto em negrito.
    # A legenda vazia evita que o Quarto transforme o selo em figura com legenda
    if(badgeSource != ""){
      dir.create(figuresDir, recursive = TRUE, showWarnings = FALSE)
      file.copy(badgeSource, file.path(figuresDir, badgeFile), overwrite = TRUE)
      badgeMarkdown <- paste0(
        "[![](figures/", badgeFile, ")",
        "{fig-alt=\"Ciclo de vida: ", stageLabel, "\"}]",
        "(https://lifecycle.r-lib.org/articles/stages.html#", lifecycleStage, ")"
      )
    } else {
      badgeMarkdown <- paste0("**[", stageLabel, "]**")
    }

    # Substitui somente a ocorrencia encontrada
    regmatches(text, badgeMatch) <- badgeMarkdown
  }
  return(text)
}

# Converte as marcacoes Rd usadas nos cabecalhos para Markdown do Quarto
ConvertRdToMarkdown <- function(text, projectFunctions, figuresDir, hasLifecycle){

  # Selo de ciclo de vida, antes das demais conversoes
  text <- ConvertLifecycleBadge(text, figuresDir, hasLifecycle)

  # Link para funcao: do projeto vira link de pagina; de pacote vira pacote::funcao
  text <- ReplaceRdMacro(text, "link", 1L, function(args, option){
    packageName <- sub(":.*$", "", option)
    if(packageName == "" && args[1L] %in% projectFunctions){
      return(paste0("[", args[1L], "](", args[1L], ".qmd)"))
    }
    if(packageName == "") return(args[1L])
    return(paste0(packageName, "::", args[1L]))
  })

  # Links externos
  text <- ReplaceRdMacro(text, "href", 2L, function(args, option){
    paste0("[", args[2L], "](", args[1L], ")")
  })
  text <- ReplaceRdMacro(text, "url", 1L, function(args, option){
    paste0("<", args[1L], ">")
  })

  # Formulas; deqn antes de eqn para nao confundir as duas macros
  text <- ReplaceRdMacro(text, "deqn", 1L, function(args, option){
    paste0("\n$$", trimws(args[1L]), "$$\n")
  })
  text <- ReplaceRdMacro(text, "eqn", 1L, function(args, option){
    paste0("$", trimws(args[1L]), "$")
  })

  # Codigo em linha; um link ja convertido nao recebe crases
  text <- ReplaceRdMacro(text, "code", 1L, function(args, option){
    if(startsWith(args[1L], "[")) return(args[1L])
    paste0("`", args[1L], "`")
  })

  # Enfase
  text <- ReplaceRdMacro(text, "emph", 1L, function(args, option){
    paste0("*", args[1L], "*")
  })
  text <- ReplaceRdMacro(text, "strong", 1L, function(args, option){
    paste0("**", args[1L], "**")
  })

  # Caractere de porcentagem escapado no Rd
  text <- gsub("\\%", "%", text, fixed = TRUE)

  return(trimws(text))
}

# Remove os involucros dontrun e donttest dos exemplos, mantendo o codigo
ConvertExamples <- function(text){
  text <- Reduce(
    f = function(texto, macroName){
      ReplaceRdMacro(texto, macroName, 1L, function(args, option){
        gsub("^\n+|\n+$", "", args[1L])
      })
    },
    x = c("dontrun", "donttest"),
    init = text
  )
  text <- gsub("\\%", "%", text, fixed = TRUE)
  return(trimws(text))
}

# Protege aspas duplas e barras invertidas em valores do cabecalho YAML
QuoteYaml <- function(text){
  text <- gsub("\\", "\\\\", text, fixed = TRUE)
  paste0("\"", gsub("\"", "\\\"", text, fixed = TRUE), "\"")
}

# Emite aviso de auditoria identificando a funcao
WarnHeader <- function(functionName, ...){
  warning(functionName, ": ", ..., call. = FALSE)
}
####
## Fim
#
