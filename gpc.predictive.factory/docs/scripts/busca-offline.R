#' @title Habilitar a Busca do Livro Aberto Direto do Disco
#'
#' @description
#' Etapa pós-renderização (`post-render` em `_quarto.yml`) que habilita a busca do livro
#' quando o `index.html` é aberto direto do disco (protocolo `file://`), sem servidor
#' local.
#'
#' @details
#' O script de busca do Quarto lê o índice `search.json` com `fetch()`, que o navegador
#' bloqueia em `file://`, e exibe um alerta. Este script:
#'
#' 1. lê o `_technical_guide/search.json` gerado pelo Quarto;
#' 1. grava o índice como variável JavaScript no início do `quarto-search.js`;
#' 1. troca a leitura via `fetch()` pelo uso dessa variável e remove o alerta.
#'
#' O arquivo alterado fica apenas em `_technical_guide/`; os arquivos do Quarto não mudam. Em uma
#' renderização parcial (um único arquivo), a busca pode não ser gerada, e o script
#' encerra sem alterações.
#'
#' @references
#' Quarto. Project Scripts (pre-render e post-render).
#' \url{https://quarto.org/docs/projects/scripts.html}
#'
#' MDN Web Docs. Fetch API. \url{https://developer.mozilla.org/en-US/docs/Web/API/Fetch_API}
#'
#' @md
#'
#' @author
#' {{< include /docs/authors.qmd >}}

## Localizar os arquivos gerados pela renderizacao
# Pasta de saida informada pelo Quarto (padrao: _technical_guide)
pastaSaida <- Sys.getenv("QUARTO_PROJECT_OUTPUT_DIR", "_technical_guide")
arquivoIndice <- file.path(pastaSaida, "search.json")
arquivoBusca <- file.path(pastaSaida, "site_libs", "quarto-search", "quarto-search.js")

# Renderizacao parcial (um unico arquivo) pode nao gerar a busca
if (!file.exists(arquivoIndice) || !file.exists(arquivoBusca)) {
  message("busca-offline: search.json ou quarto-search.js ausente; nada a fazer.")
  quit(save = "no")
}

## Ler o indice e o script de busca
# O indice e JSON valido, portanto tambem e literal JavaScript valido
indice <- paste(readLines(arquivoIndice, encoding = "UTF-8", warn = FALSE), collapse = "\n")
script <- paste(readLines(arquivoBusca, encoding = "UTF-8", warn = FALSE), collapse = "\n")

# Evita aplicar o ajuste duas vezes no mesmo arquivo
marcador <- "/* pf: busca offline */"
if (grepl(marcador, script, fixed = TRUE)) {
  script <- sub("(?s)^.*?/\\* pf: fim do indice \\*/\n", "", script, perl = TRUE)
}

## Remover o alerta de file:// e a leitura via fetch()
# Desativa a condicao que exibe o alerta e interrompe a busca
script <- sub('window.location.protocol === "file:" && !shownWarning',
              'false', script, fixed = TRUE)

# Substitui o fetch() por uma resposta montada com o indice embutido
script <- sub('await fetch(offsetURL("search.json"))',
              '{ status: 200, json: () => Promise.resolve(window.__pfSearchData) }',
              script, fixed = TRUE)

if (!grepl("__pfSearchData", script, fixed = TRUE)) {
  warning("busca-offline: trecho do quarto-search.js nao encontrado; ",
          "verifique a versao do Quarto.")
  quit(save = "no")
}

## Gravar o script com o indice embutido no inicio
cabecalho <- paste0(marcador, "\nwindow.__pfSearchData = ", indice,
                    ";\n/* pf: fim do indice */\n")
writeLines(paste0(cabecalho, script), arquivoBusca, useBytes = TRUE)
message("busca-offline: indice embutido em ", arquivoBusca)
