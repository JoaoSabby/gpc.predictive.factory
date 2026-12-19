#!/usr/bin/env bash
#' @title Renderizar os Diagramas Mermaid 12 em SVG
#'
#' @description
#' Converte os diagramas de `diagramas/*.mmd` em SVG na pasta `images/diagramas/`, com o
#' Mermaid CLI. É usado para os tipos ausentes no Mermaid embarcado no Quarto 1.8
#' (`ishikawa-beta` e `treeView-beta`); os demais diagramas ficam no próprio capítulo.
#'
#' @details
#' Dependências: Node.js, `@mermaid-js/mermaid-cli` (Mermaid 12) e um Chrome local,
#' indicado em `diagramas/puppeteer.json`. O tema e as variáveis ficam em
#' `diagramas/mermaid-config.json`. Uso, na pasta do livro (`gpc.predictive.factory/docs`):
#'
#' ```bash
#' bash scripts/diagramas.sh
#' ```
#'
#' @references
#' Mermaid. Diagram Syntax.
#' https://mermaid.js.org/intro/syntax-reference.html
#'
#' Mermaid CLI.
#' https://github.com/mermaid-js/mermaid-cli
#'
#' @md
#'
#' @author
#' {{< include /docs/authors.qmd >}}

# Interrompe na primeira falha
set -euo pipefail

# Executavel do mermaid-cli (instalacao local ou npx)
MMDC="${MMDC:-npx --yes @mermaid-js/mermaid-cli}"

# Renderiza cada diagrama com fundo branco
for origem in diagramas/*.mmd; do
  destino="images/diagramas/$(basename "${origem%.mmd}").svg"
  $MMDC -p diagramas/puppeteer.json -c diagramas/mermaid-config.json -b white -i "$origem" -o "$destino"
done
