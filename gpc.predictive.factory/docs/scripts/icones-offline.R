#' @title Remoção de Ícones de Marcas de Terceiros da Biblioteca Bootstrap Icons
#'
#' @description
#' Etapa pós-renderização que remove da cópia da biblioteca Bootstrap Icons, gerada pelo
#' Quarto na pasta de saída, as classes de ícones de marcas de serviços de terceiros que
#' não são usadas pelo guia.
#'
#' @details
#' O Quarto copia para `site_libs/bootstrap/bootstrap-icons.css` a folha de estilos
#' completa da biblioteca, com uma classe por ícone. O script lê esse arquivo na pasta de
#' saída (variável `QUARTO_PROJECT_OUTPUT_DIR`, padrão `_technical_guide`), remove as regras cujo
#' glifo está listado em `glifosRemovidos` (pontos de código da fonte de ícones) e grava o
#' arquivo. Os arquivos do Quarto e das
#' fontes do guia não são alterados; quando o arquivo não existe (renderização parcial),
#' o script não faz nada.
#'
#' @references
#' Bootstrap Icons. Official open source SVG icon library for Bootstrap.
#' \url{https://icons.getbootstrap.com/}
#'
#' Quarto. Project Scripts: pre-render and post-render.
#' \url{https://quarto.org/docs/projects/scripts.html}
#'
#' @md
#'
#' @author
#' {{< include /docs/authors.qmd >}}

## Localizar a folha de estilos gerada
# Pasta de saida informada pelo Quarto (padrao: _technical_guide)
pastaSaida <- Sys.getenv("QUARTO_PROJECT_OUTPUT_DIR", "_technical_guide")
arquivoIcones <- file.path(pastaSaida, "site_libs", "bootstrap", "bootstrap-icons.css")

## Remover as classes nao usadas
# Pontos de codigo dos glifos de marcas de terceiros nao usadas
glifosRemovidos <- c("f912", "f914", "f915")
if (file.exists(arquivoIcones)) {
  # Le a folha de estilos como texto unico
  conteudo <- paste(readLines(arquivoIcones, warn = FALSE), collapse = "\n")
  # Remove a regra ::before de cada glifo listado
  padrao <- paste0("\\.bi-[a-z0-9-]+::before *\\{ *content: *\"\\\\(", paste(glifosRemovidos, collapse = "|"), ")\"; *\\}\\n?")
  conteudo <- gsub(padrao, "", conteudo, perl = TRUE)
  # Grava o arquivo alterado na pasta de saida
  writeLines(conteudo, arquivoIcones)
}

####
## Fim
#
