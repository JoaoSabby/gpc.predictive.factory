#' @title Gerar a Tabela de Licenças dos Pacotes R a partir do CSV
#'
#' @description
#' Etapa pré-renderização (`pre-render` em `_quarto.yml`) que lê o arquivo
#' `apendices/licencas-pacotes.csv` e grava `apendices/_licencas-pacotes.qmd`, incluído no
#' apêndice de licenças, com uma linha por licença e a lista dos pacotes que a adotam.
#'
#' @details
#' O CSV é gerado pela função `ExportPackageLicenses()` de `gpc.gerais`, com as colunas
#' `Licenca`, `Quantidade` e `Pacotes` (`<pacote> v<versão>`, separados por `; `). Cada
#' identificador SPDX da coluna `Licenca` vira link para o texto da licença na lista SPDX;
#' a licença própria do pacote (`file LICENSE`) fica sem link. O caractere `|`, que separa
#' licenças alternativas, é escapado para não quebrar a tabela Markdown.
#'
#' Execução manual, a partir da pasta do livro (`gpc.predictive.factory/docs`): `Rscript scripts/licencas.R`. Sem o CSV,
#' o script encerra sem alterações.
#'
#' @references
#' Linux Foundation. SPDX License List. \url{https://spdx.org/licenses/}
#'
#' Quarto. Project Scripts (pre-render e post-render).
#' \url{https://quarto.org/docs/projects/scripts.html}
#'
#' @md
#'
#' @author
#' {{< include /docs/authors.qmd >}}

# Arquivos de entrada e de saida
csvPath <- file.path("apendices", "licencas-pacotes.csv")
saidaPath <- file.path("apendices", "_licencas-pacotes.qmd")

# Sem o CSV, encerra sem alterar a tabela existente
if(!file.exists(csvPath)){
  message("CSV de licenças não encontrado: ", csvPath)
  quit(save = "no", status = 0L)
}

# Le o CSV gerado por ExportPackageLicenses()
licencas <- utils::read.csv(csvPath, encoding = "UTF-8", stringsAsFactors = FALSE)

# Cada identificador SPDX vira link para o texto da licenca; alternativas separadas por |;
# Unlimited (sem restricao, convencao do R) nao consta da lista SPDX e fica sem link
licencaLinks <- vapply(licencas$Licenca, function(licenca){
  partes <- trimws(strsplit(licenca, "|", fixed = TRUE)[[1L]])
  links <- ifelse(
    grepl("^[A-Za-z0-9.+-]+$", partes) & partes != "Unlimited",
    paste0("[", partes, "](https://spdx.org/licenses/", partes, ".html)"),
    partes
  )
  paste(links, collapse = " \\| ")
}, character(1L), USE.NAMES = FALSE)

# Tabela Markdown com a quantidade de pacotes de cada licenca
linhas <- c(
  "<!-- Gerado por scripts/licencas.R a partir de apendices/licencas-pacotes.csv. -->",
  "",
  ": Licenças dos pacotes R da Predictive Factory {#tbl-licencas-pacotes tbl-colwidths=\"[22,8,70]\"}",
  "",
  "| Licença | Pacotes | Pacotes e versões |",
  "|:---|---:|:---|",
  paste0("| ", licencaLinks, " | ", licencas$Quantidade, " | ",
         gsub("|", "\\|", licencas$Pacotes, fixed = TRUE), " |")
)

# Grava a tabela em UTF-8
writeLines(enc2utf8(linhas), saidaPath, useBytes = TRUE)
message("Gerado: ", saidaPath, " (", nrow(licencas), " licenças, ",
        sum(licencas$Quantidade), " pacotes)")
