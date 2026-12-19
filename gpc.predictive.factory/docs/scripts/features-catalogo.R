#' @title Gerar o Catálogo de Features por Lineage e as Regras da Feature Store
#'
#' @description
#' Gera `implementacao/_features-catalogo.qmd`, incluído no capítulo Features, com uma
#' tabela por lineage: nome da feature, domínio matemático, descrição e nome adotado no
#' estudo de referência. Gera também `Sources/feature_store_rules.yaml`, com as regras de
#' cada coluna de `ML_FEATURE_STORE` usadas pelos relatórios do pointblank.
#'
#' @details
#' Fontes:
#'
#' - cabeçalho roxygen de cada `GenerateFeatureLineage_IM_ML_*.R`: título, features e
#'     descrições (tabelas com a feature entre crases na primeira coluna);
#' - corpo de cada lineage: datas usadas em `DbBindVariables()`, que indicam as
#'     aggregation windows;
#' - DDL Oracle de `ML_FEATURE_STORE`: tipo de cada coluna e restrições `CHECK`, que
#'     definem o domínio no catálogo;
#' - DDL DuckDB de `ML_FEATURE_STORE`: tipo, `NOT NULL` e `CHECK` de cada coluna, que
#'     definem as regras do arquivo YAML;
#' - `dados/features-estudo.csv`: correspondência entre o nome no código e o nome no
#'     estudo de Brito et al. (2026), extraída da planilha de análise descritiva.
#'
#' Features sem descrição recebem `[DESCRICAO PENDENTE]`. No arquivo de regras, uma
#' restrição `CHECK` vira regra de lista (`in_set`), de faixa (`between`) ou de mínimo
#' (`gte`, `gt`) somente quando representa o predicado inteiro; os demais predicados
#' seguem como expressão SQL (`expr`), precedida de `IS NULL OR` nas colunas que aceitam
#' nulo, como no próprio `CHECK`. As regras implícitas no tipo também entram: a lista de
#' valores de uma coluna `ENUM` vira `in_set`, e um inteiro sem sinal sem outra restrição
#' recebe o mínimo zero (`gte`). Colunas desdobradas por grupo de produto herdam a
#' lineage da feature de mesma raiz.
#'
#' Uso, na pasta do livro (`gpc.predictive.factory/docs`):
#'
#' ```bash
#' Rscript scripts/features-catalogo.R
#' ```
#'
#' @references
#' Brito, J. B. G. et al. (2026). Predicting and Explaining Customer Data Sharing in the
#' Open Banking. CCIS 2561, 93-105.
#' https://doi.org/10.1007/978-3-032-25314-9_8
#'
#' @md
#'
#' @author
#' {{< include /docs/authors.qmd >}}

# Garante leitura e gravacao em UTF-8
if(!isTRUE(l10n_info()[["UTF-8"]])){
  invisible(Sys.setlocale("LC_CTYPE", "C.UTF-8"))
}

# Caminhos das fontes e dos resultados
funcoesDir <- "../Funcoes"
ddlOraclePath <- "../Sources/oracle_predictive_factory_create_tables_ML.sql"
ddlDuckdbPath <- "../Sources/duckdb_predictive_factory_create_tables_ML.sql"
estudoPath <- "dados/features-estudo.csv"
saidaPath <- "implementacao/_features-catalogo.qmd"
regrasPath <- "../Sources/feature_store_rules.yaml"

# Rotulos das aggregation windows pelas datas usadas nas lineages
janelasRotulo <- c(
  dataFeatures = "snapshot",
  dataFeaturesSnapshot = "snapshot",
  dataFeaturesSummary = "summary window",
  dataFeaturesLandmark = "landmark window"
)

# Colunas de chave, que nao pertencem a nenhuma lineage
colunasChave <- c(
  ID_ML_FEATURE_GENERATION = "Identificador da geração de features (`ML_FEATURE_GENERATION`)",
  DATA_REFERENCIA = "Data de referência da geração, sempre no dia 01 do mês",
  SEQUENCIA_CLIENTE = "Identificador do cliente"
)

# Le um arquivo de texto em UTF-8 como uma unica string
LerTexto <- function(caminho){
  paste(readLines(caminho, encoding = "UTF-8", warn = FALSE), collapse = "\n")
}

# Extrai os grupos de captura de todas as ocorrencias de uma expressao regular
# (matriz com uma linha por ocorrencia; a primeira coluna e a ocorrencia inteira)
CapturarTodos <- function(texto, padrao){
  resultado <- regmatches(texto, gregexec(padrao, texto, perl = TRUE))[[1L]]
  if(length(resultado) == 0L) return(matrix(character(0L), nrow = 0L, ncol = 1L))
  t(resultado)
}

# Extrai os grupos de captura da primeira ocorrencia de uma expressao regular em cada
# elemento de um vetor (NULL no elemento sem ocorrencia)
Capturar <- function(texto, padrao){
  lapply(regmatches(texto, regexec(padrao, texto, perl = TRUE)), function(m){
    if(length(m) == 0L) NULL else m
  })
}

# Mantem a ultima definicao de cada nome em um vetor nomeado, como em um dicionario
UltimoPorNome <- function(valores){
  valores[!duplicated(names(valores), fromLast = TRUE)]
}

# Le os tipos das colunas e as condicoes CHECK do DDL Oracle de ML_FEATURE_STORE
LerTiposChecksOracle <- function(caminho){
  texto <- LerTexto(caminho)
  # Secao da tabela ML_FEATURE_STORE no script unico das tabelas ML_*
  texto <- strsplit(texto, "-- ML_FEATURE_STORE\n", fixed = TRUE)[[1L]][2L]
  texto <- strsplit(texto, "-- ML_MODEL_REGISTRY\n", fixed = TRUE)[[1L]][1L]
  m <- CapturarTodos(texto, "(?m)^\\s+\"(\\w+)\"\\s+(\\w+(?:\\(\\s*\\d+(?:\\s*,\\s*\\d+)?\\s*(?:BYTE|CHAR)?\\))?)")
  tipos <- UltimoPorNome(stats::setNames(m[, 3L], m[, 2L]))
  corpos <- CapturarTodos(texto, "(?s)CHECK \\((.*?)\\)\\s*ENABLE")[, 2L]
  colunas <- vapply(Capturar(corpos, "\"(\\w+)\""), function(m) if(is.null(m)) NA_character_ else m[2L], "")
  corpos <- trimws(gsub("\\s+", " ", corpos[!is.na(colunas)]))
  list(tipos = tipos, checks = UltimoPorNome(stats::setNames(corpos, colunas[!is.na(colunas)])))
}

# Converte o tipo e o CHECK de uma coluna em notacao de conjunto
FormatarDominio <- function(coluna, tipos, checks){
  tipo <- if(coluna %in% names(tipos)) tipos[[coluna]] else ""
  inteiro <- startsWith(tipo, "NUMBER") && !grepl("NUMBER\\(\\s*\\d+\\s*,\\s*[1-9]", tipo, perl = TRUE)
  base <- if(inteiro) "\\mathbb{Z}" else "\\mathbb{R}"
  condicao <- if(coluna %in% names(checks)) checks[[coluna]] else ""
  lista <- Capturar(condicao, "IN \\((.*)\\)")[[1L]]
  faixa <- Capturar(condicao, "BETWEEN ('?)(-?[\\d.]+)'? AND '?(-?[\\d.]+)'?")[[1L]]
  if(!is.null(lista)){
    itens <- trimws(strsplit(lista[2L], ",", fixed = TRUE)[[1L]])
    texto <- startsWith(itens, "'")
    # Listas longas viram codigos separados por virgula e espaco, que quebram a linha
    # naturalmente; um conjunto em notacao matematica nao quebra e estoura a tabela
    if(length(itens) > 4L){
      return(sprintf("%d categorias: %s", length(itens), paste0("`", gsub("'", "", itens, fixed = TRUE), "`", collapse = ", ")))
    }
    itens[texto] <- paste0("\\texttt{", gsub("_", "\\_", gsub("'", "", itens[texto], fixed = TRUE), fixed = TRUE), "}")
    return(paste0("$\\{", paste(itens, collapse = ", "), "\\}$"))
  }
  # Faixa entre aspas: codigo de texto (ex.: VegPerfilCliente); sem aspas: faixa numerica
  if(!is.null(faixa) && nzchar(faixa[2L])) return(sprintf("códigos de texto de `%s` a `%s`", faixa[3L], faixa[4L]))
  if(!is.null(faixa)) return(sprintf("$\\{%s, \\ldots, %s\\}$", faixa[3L], faixa[4L]))
  if(grepl(">= 0", condicao, fixed = TRUE)) return(sprintf("$%s_{\\ge 0}$", base))
  if(startsWith(tipo, "VARCHAR")) return("categorias de texto")
  sprintf("$%s$", base)
}

# Converte \eqn{...} do roxygen em matematica inline do Markdown, respeitando chaves
# aninhadas no conteudo
ConverterEqn <- function(texto){
  inicio <- regexpr("\\eqn{", texto, fixed = TRUE)
  if(inicio < 0L) return(texto)
  resto <- substring(texto, inicio + 5L)
  caracteres <- strsplit(resto, "")[[1L]]
  nivel <- 1L + cumsum((caracteres == "{") - (caracteres == "}"))
  fim <- which(nivel == 0L)[1L]
  if(is.na(fim)) fim <- length(caracteres) + 1L
  paste0(
    substring(texto, 1L, inicio - 1L), "$", substring(resto, 1L, fim - 1L), "$",
    ConverterEqn(substring(resto, fim + 1L))
  )
}

# Extrai titulo, features, descricoes e datas de uma lineage
LerLineage <- function(caminho){
  linhas <- readLines(caminho, encoding = "UTF-8", warn = FALSE)
  ehRoxy <- startsWith(linhas, "#'")
  roxy <- ifelse(startsWith(linhas[ehRoxy], "#' "), substring(linhas[ehRoxy], 4L), substring(linhas[ehRoxy], 3L))
  codigo <- paste(linhas[!ehRoxy], collapse = "\n")
  titulo <- Capturar(paste(roxy, collapse = "\n"), "@title (.*)")[[1L]][2L]
  # Percorre as linhas da tabela: a linha com a feature entre crases abre um item, as
  # linhas de continuacao estendem a descricao e qualquer outra linha fecha o item
  estado <- Reduce(function(acumulado, linha){
    inicio <- Capturar(linha, "^\\|\\s*`([A-Za-z]\\w*)`\\s*\\|\\s*(.*?)\\s*\\|?\\s*$")[[1L]]
    continua <- Capturar(linha, "^\\|\\s+\\|\\s*(.*?)\\s*\\|?\\s*$")[[1L]]
    n <- length(acumulado$features)
    if(!is.null(inicio)){
      acumulado$features[[n + 1L]] <- c(inicio[2L], inicio[3L])
      acumulado$aberto <- TRUE
    } else if(!is.null(continua) && acumulado$aberto){
      acumulado$features[[n]][2L] <- trimws(paste(acumulado$features[[n]][2L], continua[2L]))
    } else if(!startsWith(linha, "|")){
      acumulado$aberto <- FALSE
    }
    acumulado
  }, roxy, list(features = list(), aberto = FALSE))
  datas <- sort(unique(CapturarTodos(codigo, "DbBindVariables\\(\"(\\w+)\"\\)")[, 2L]), method = "radix")
  list(titulo = titulo, features = estado$features, datas = datas)
}

# Gera o arquivo de regras da feature store para os relatorios do pointblank
GerarRegras <- function(lineagePorFeature, descricaoPorFeature){
  texto <- LerTexto(ddlDuckdbPath)
  texto <- strsplit(texto, "CREATE TABLE IF NOT EXISTS dk.ML_FEATURE_STORE (", fixed = TRUE)[[1L]][2L]
  texto <- strsplit(texto, "\n);", fixed = TRUE)[[1L]][1L]
  colunas <- CapturarTodos(texto, "(?m)^\\s+\"?([A-Za-z]\\w*)\"?\\s+(INTEGER|UTINYINT|USMALLINT|UINTEGER|BOOLEAN|DECIMAL\\(\\d+,\\d+\\)|ENUM\\([^)]*\\)|VARCHAR|DATE)\\s*(NOT NULL)?")
  corpos <- CapturarTodos(texto, "(?m)CHECK \\( (.*?) \\),?$")[, 2L]
  # A coluna do CHECK e o primeiro identificador, inclusive dentro de funcao (ex.: LENGTH)
  nomesCheck <- vapply(Capturar(corpos, "^(?:\\w+\\()?\"(\\w+)\""), function(m) if(is.null(m)) NA_character_ else m[2L], "")
  checks <- UltimoPorNome(stats::setNames(corpos[!is.na(nomesCheck)], nomesCheck[!is.na(nomesCheck)]))
  descricaoPorFeature <- c(descricaoPorFeature, colunasChave)
  raizes <- vapply(strsplit(names(lineagePorFeature), "_", fixed = TRUE), `[`, "", 1L)
  regras <- lapply(seq_len(nrow(colunas)), function(i){
    nome <- colunas[i, 2L]
    notNull <- nzchar(colunas[i, 4L])
    lineage <- if(nome %in% names(lineagePorFeature)) lineagePorFeature[[nome]] else "CHAVE"
    descricao <- if(nome %in% names(descricaoPorFeature)) descricaoPorFeature[[nome]] else ""
    # Colunas desdobradas por grupo (ex.: Montante_BAN_CARTAO) herdam a lineage da
    # feature de mesma raiz documentada no cabecalho
    if(!(nome %in% names(lineagePorFeature)) && !(nome %in% names(colunasChave))){
      raiz <- names(lineagePorFeature)[raizes == strsplit(nome, "_", fixed = TRUE)[[1L]][1L]]
      if(length(raiz) > 0L){
        lineage <- lineagePorFeature[[raiz[1L]]]
        descricao <- sprintf("Desdobramento por grupo de produto de `%s`", raiz[1L])
      }
    }
    tipo <- colunas[i, 3L]
    regra <- list(column = nome, lineage = lineage, data_type = tipo, not_null = notNull, description = descricao)
    # Regras implicitas no tipo: a lista do ENUM e o minimo zero dos inteiros sem sinal
    if(startsWith(tipo, "ENUM")){
      valores <- CapturarTodos(tipo, "'([^']*)'")[, 2L]
      regra$rule <- list(type = "in_set", set = as.list(valores))
    } else if(tipo %in% c("UTINYINT", "USMALLINT", "UINTEGER") && !(nome %in% names(checks))){
      regra$rule <- list(type = "gte", value = 0)
    }
    if(!(nome %in% names(checks))) return(regra)
    condicao <- checks[[nome]]
    regra$check_sql <- condicao
    # Regras simples somente quando representam o predicado inteiro; predicados
    # compostos (ex.: faixa OR valor especial) seguem como expressao SQL completa
    lista <- Capturar(condicao, "^\"\\w+\" IN \\((.*)\\)$")[[1L]]
    faixa <- Capturar(condicao, "^\"\\w+\" BETWEEN (-?[\\d.]+) AND (-?[\\d.]+)$")[[1L]]
    minimo <- Capturar(condicao, "^\"\\w+\" (>=|>) (-?[\\d.]+)$")[[1L]]
    if(!is.null(lista)){
      itens <- trimws(strsplit(lista[2L], ",", fixed = TRUE)[[1L]])
      conjunto <- lapply(itens, function(item){
        if(startsWith(item, "'")) gsub("'", "", item, fixed = TRUE)
        else if(grepl(".", item, fixed = TRUE)) as.numeric(item)
        else as.integer(item)
      })
      regra$rule <- list(type = "in_set", set = conjunto)
    } else if(!is.null(faixa)){
      regra$rule <- list(type = "between", left = as.numeric(faixa[2L]), right = as.numeric(faixa[3L]))
    } else if(!is.null(minimo)){
      regra$rule <- list(type = if(minimo[2L] == ">=") "gte" else "gt", value = as.numeric(minimo[3L]))
    } else {
      # O CHECK aceita NULL; a expressao repete essa semantica nas colunas opcionais
      sqlRegra <- gsub("\"", "", condicao, fixed = TRUE)
      if(!notNull) sqlRegra <- sprintf("%s IS NULL OR (%s)", nome, sqlRegra)
      regra$rule <- list(type = "expr", sql = sqlRegra)
    }
    regra
  })
  # Cabecalho roxy2 do arquivo gerado
  cabecalho <- c(
    "#' @title Regras das colunas de ML_FEATURE_STORE para os relatórios do pointblank",
    "#'",
    "#' @description",
    "#' Uma entrada por coluna de `ML_FEATURE_STORE`, com a lineage, o tipo no DuckDB, a",
    "#' obrigatoriedade, a descrição e a regra de domínio, usadas por",
    "#' `PublishPointblankAgent()` (validação) e `PublishPointblankInformant()` (informações).",
    "#'",
    "#' @details",
    "#' Arquivo gerado por `scripts/features-catalogo.R` a partir do DDL DuckDB de",
    "#' `ML_FEATURE_STORE` (tipos, `NOT NULL` e `CHECK`) e dos cabeçalhos roxygen das",
    "#' lineages (descrições); não deve ser editado manualmente. A regra (`rule`) é uma",
    "#' lista de valores (`in_set`), uma faixa (`between`), um mínimo (`gte`, `gt`), uma",
    "#' expressão SQL (`expr`) ou ausente, quando a coluna não tem restrição de domínio.",
    "#'",
    "#' @references",
    "#' Iannone, R.; Vargas, M. pointblank: Data Validation and Organization of Metadata.",
    "#' \\url{https://rstudio.github.io/pointblank/}",
    "#'",
    "#' @md",
    "#'",
    "#' @author",
    "#' {{< include /docs/authors.qmd >}}"
  )
  corpo <- yaml::as.yaml(regras, handlers = list(logical = yaml::verbatim_logical))
  writeLines(c(cabecalho, sub("\n$", "", corpo)), regrasPath, useBytes = TRUE)
  length(regras)
}

# Fontes do catalogo: DDL Oracle e correspondencia com o estudo (primeira ocorrencia)
oracle <- LerTiposChecksOracle(ddlOraclePath)
estudoTabela <- utils::read.csv(estudoPath, colClasses = "character", encoding = "UTF-8")
estudoTabela <- estudoTabela[!duplicated(estudoTabela$variavel), , drop = FALSE]
estudo <- stats::setNames(estudoTabela$feature_estudo, estudoTabela$variavel)

# Leitura das lineages, em ordem de nome de arquivo
arquivos <- sort(list.files(funcoesDir, pattern = "^GenerateFeatureLineage_IM_ML_.*\\.R$", full.names = TRUE), method = "radix")
lineages <- lapply(arquivos, function(caminho){
  nome <- sub("\\.R$", "", sub("^GenerateFeatureLineage_IM_ML_", "", basename(caminho)))
  lineage <- LerLineage(caminho)
  lineage$nome <- nome
  lineage$ancora <- paste0("sec-lineage-", gsub("_", "-", tolower(nome), fixed = TRUE))
  rotulos <- unname(janelasRotulo[lineage$datas[lineage$datas %in% names(janelasRotulo)]])
  lineage$janelas <- if(length(rotulos) > 0L) paste(unique(rotulos), collapse = ", ") else "snapshot"
  lineage$features <- Filter(function(f) !(f[1L] %in% c("SEQUENCIA_CLIENTE", "DATA_REFERENCIA")), lineage$features)
  lineage
})

# Linhas de cada tabela por lineage, com o nome no estudo (exato ou pela raiz do nome)
linhasFeatures <- lapply(lineages, function(lineage){
  vapply(lineage$features, function(f){
    nomeEstudo <- if(f[1L] %in% names(estudo)) estudo[[f[1L]]] else NA_character_
    if(is.na(nomeEstudo)){
      prefixos <- estudo[startsWith(names(estudo), paste0(f[1L], "_"))]
      if(length(prefixos) > 0L) nomeEstudo <- strsplit(prefixos[[1L]], "_", fixed = TRUE)[[1L]][1L]
    }
    texto <- if(nzchar(f[2L])) gsub("|", "\\|", ConverterEqn(f[2L]), fixed = TRUE) else "[DESCRICAO PENDENTE]"
    estudoTexto <- if(is.na(nomeEstudo)) "\u2014" else paste0("`", nomeEstudo, "`")
    paste0("| `", f[1L], "` | ", FormatarDominio(f[1L], oracle$tipos, oracle$checks), " | ", texto, " | ", estudoTexto, " |")
  }, "")
})
mapeadas <- sum(vapply(linhasFeatures, function(l) sum(!endsWith(l, "| \u2014 |")), 0))
total <- sum(lengths(linhasFeatures))

# Montagem do arquivo incluido no capitulo Features
resumo <- c(
  "| Lineage | Aggregation windows | Features |", "|:---|:---|:---:|",
  vapply(lineages, function(l) sprintf("| [`%s`](#%s) | %s | %d |", l$nome, l$ancora, l$janelas, length(l$features)), "")
)
blocos <- unlist(Map(function(l, linhas){
  c("", sprintf("### %s {#%s .unnumbered}", l$nome, l$ancora), "",
    sprintf("*%s.* Aggregation windows: %s.", l$titulo, l$janelas), "",
    "| Feature | Domínio | Descrição | Nome no estudo |", "|:---|:---|:---|:---|", linhas)
}, lineages, linhasFeatures))
saida <- c(
  "<!-- Gerado por scripts/features-catalogo.R. Nao editar a mao. -->", "",
  sprintf(": Lineages, aggregation windows e número de features (%d features; %d com nome no estudo) {#tbl-lineages-resumo tbl-colwidths=\"[34,50,16]\"}", total, mapeadas),
  "", resumo, blocos
)
dir.create(dirname(saidaPath), showWarnings = FALSE, recursive = TRUE)
writeLines(saida, saidaPath, useBytes = TRUE)
cat(sprintf("%d features, %d com nome no estudo\n", total, mapeadas))

# Regras da feature store, com lineage e descricao de cada feature (ultima definicao)
pares <- unlist(lapply(lineages, function(l) lapply(l$features, function(f) c(f[1L], l$nome, if(nzchar(f[2L])) ConverterEqn(f[2L]) else ""))), recursive = FALSE)
nomesFeature <- vapply(pares, `[`, "", 1L)
lineagePorFeature <- UltimoPorNome(stats::setNames(vapply(pares, `[`, "", 2L), nomesFeature))
descricaoPorFeature <- UltimoPorNome(stats::setNames(vapply(pares, `[`, "", 3L), nomesFeature))
# A ordem de insercao (primeira ocorrencia) decide a raiz dos desdobramentos por grupo
ordem <- unique(nomesFeature)
cat(sprintf("%d colunas em %s\n", GerarRegras(lineagePorFeature[ordem], descricaoPorFeature[ordem]), regrasPath))
