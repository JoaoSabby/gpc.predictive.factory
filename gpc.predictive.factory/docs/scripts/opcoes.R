#' @title Gerar a Página de Opções do Livro a partir do options.yaml
#'
#' @description
#' Gera `implementacao/opcoes.qmd`, incluída no livro HTML e no `ebook_pdf.qmd`, com uma
#' seção por opção do arquivo `Sources/options.yaml` do projeto.
#'
#' @details
#' Uso, a partir da pasta do livro (`gpc.predictive.factory/docs`):
#' `Rscript scripts/opcoes.R ..`
#' (ou com a variável `PF_PROJETO`).
#'
#' Entrada: `<projeto>/Sources/options.yaml`, com a chave, o valor padrão (`value`, em
#' JSON) e a descrição em Markdown (`description`) de cada opção. Cada seção da página
#' traz o título, o valor padrão em JSON e a descrição. A página não deve ser editada
#' manualmente: o conteúdo vem do `options.yaml`.
#'
#' @references
#' YAML Ain't Markup Language (YAML) Version 1.2. \url{https://yaml.org/spec/1.2.2/}
#'
#' @md
#'
#' @author
#' {{< include /docs/authors.qmd >}}

# Garante leitura e gravacao em UTF-8
if(!isTRUE(l10n_info()[["UTF-8"]])){
  invisible(Sys.setlocale("LC_CTYPE", "C.UTF-8"))
}

# Pasta do projeto (argumento ou variavel PF_PROJETO)
argumentos <- commandArgs(trailingOnly = TRUE)
projetoPath <- if(length(argumentos) > 0L) argumentos[1L] else Sys.getenv("PF_PROJETO", "..")
arquivoOpcoes <- file.path(projetoPath, "Sources", "options.yaml")
opcoes <- yaml::read_yaml(arquivoOpcoes)

# Secao de cada opcao: titulo, valor padrao em JSON e descricao
secoes <- unlist(lapply(names(opcoes), function(chave){
  valor <- if(is.null(opcoes[[chave]]$value)){
    "null"
  } else {
    as.character(jsonlite::toJSON(opcoes[[chave]]$value, auto_unbox = TRUE, pretty = TRUE, digits = NA))
  }
  c(
    paste0("### `", chave, "` {#opt-", gsub("_", "-", chave), " .unnumbered}"),
    "",
    "Valor padrão:",
    "",
    "```json",
    valor,
    "```",
    "",
    opcoes[[chave]]$description,
    ""
  )
}))

# Tabela-resumo das opcoes
resumo <- c(
  "| Opção | Valor padrão |",
  "|---|---|",
  vapply(names(opcoes), function(chave){
    valor <- if(is.null(opcoes[[chave]]$value)) "null (calculado)" else as.character(jsonlite::toJSON(opcoes[[chave]]$value, auto_unbox = TRUE, digits = NA))
    valor <- if(nchar(valor) > 40L) "vetor ou objeto (ver descrição)" else paste0("`", valor, "`")
    paste0("| [`", chave, "`](#opt-", gsub("_", "-", chave), ") | ", valor, " |")
  }, character(1L))
)

# Pagina completa
pagina <- c(
  "<!-- Gerado por scripts/opcoes.R a partir de Sources/options.yaml. Nao editar. -->",
  "",
  "# Opções {#sec-opcoes}",
  "",
  "As opções `predy_*` regem o comportamento dos algoritmos da Predictive Factory: motor de",
  "modelagem, tuning, seleção de features, balanceamento de classes e paralelismo. Os",
  "valores e as descrições ficam em um único arquivo, `Sources/options.yaml`, e esta página",
  "é gerada dele.",
  "",
  "## Armazenamento e acesso {#opcoes-armazenamento}",
  "",
  "No início de cada execução, `SetOptions()` carrega o arquivo na tabela",
  "`im.ML_LIBRARY_OPTION`, no DuckDB em memória servido pelo Quack. Como o catálogo `im` é",
  "acessado como cliente pelo processo principal e por todos os workers do `crew`, uma",
  "única cópia das opções atende a todos os processos paralelos.",
  "",
  "| Coluna | Tipo | Conteúdo |",
  "|---|---|---|",
  "| `OPTION_KEY` | `VARCHAR` (chave primária) | nome da opção |",
  "| `OPTION_VALUE` | `JSON` | valor: escalar, vetor ou objeto |",
  "| `OPTION_DESCRIPTION` | `VARCHAR` | descrição em Markdown |",
  "",
  "| Função | Uso |",
  "|---|---|",
  "| `SetOptions()` | carrega `Sources/options.yaml` em `im.ML_LIBRARY_OPTION` (em `RunPipeline()`) |",
  "| `GetOption(key)` | lê o valor de uma opção, convertido do JSON para o tipo do R |",
  "| `SetOption(key, value)` | altera uma opção durante a execução, para todos os processos |",
  "",
  "Uma única coluna `JSON` substitui colunas por tipo (inteiro, número, binário, texto),",
  "porque várias opções são vetores ou listas (por exemplo, `predy_engine_model_xgboost` e",
  "`predy_balance_class`). O JSON é lido do mesmo modo por R, Python ou Julia, e a",
  "tabela pode ser consultada por SQL: `SELECT OPTION_VALUE->>'method' FROM",
  "im.ML_LIBRARY_OPTION WHERE OPTION_KEY = 'predy_balance_class'`.",
  "",
  "::: {.callout-note appearance=\"simple\"}",
  "## Valores calculados",
  "",
  "O valor `null` em `predy_threads_limit` usa a opção corporativa `threads_limit`, e em",
  "`predy_tune_threads_inner` é calculado como",
  "$\\lfloor (\\text{threads\\_limit} - 2) / \\text{tune\\_num\\_folds} \\rfloor$.",
  ":::",
  "",
  "## Resumo {#opcoes-resumo}",
  "",
  resumo,
  "",
  "## Descrição das opções {#opcoes-descricao}",
  "",
  secoes
)

writeLines(pagina, file.path("implementacao", "opcoes.qmd"), useBytes = TRUE)
message("Gerado: implementacao/opcoes.qmd (", length(opcoes), " opções).")
