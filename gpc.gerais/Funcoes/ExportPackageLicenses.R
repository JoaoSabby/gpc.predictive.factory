#' @title Exportar as Licenças dos Pacotes R Agrupadas por Licença
#'
#' @usage
#' ExportPackageLicenses(
#'   packages,
#'   path,
#'   dependencies = TRUE,
#'   packageDb = NULL
#' )
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Levanta a versão e a licença declarada de cada pacote R informado e, opcionalmente, das
#' dependências, normaliza os nomes das licenças, agrupa os pacotes por licença e grava o
#' resultado em CSV. O arquivo alimenta o apêndice de licenças do livro da Predictive
#' Factory, em que cada linha traz uma licença e a lista dos pacotes que a adotam.
#'
#' @details
#' A licença vem do campo `License` do arquivo `DESCRIPTION` de cada pacote, lido de
#' `packageDb`. Com `packageDb = NULL`, usa os pacotes instalados na sessão
#' (\code{\link[utils]{installed.packages}}); uma matriz do mesmo formato, como a de
#' \code{\link[utils]{available.packages}} com `fields = "License"`, permite levantar as
#' licenças a partir de um repositório, sem instalar os pacotes.
#'
#' Com `dependencies = TRUE`, entram as dependências recursivas de `Depends`, `Imports` e
#' `LinkingTo` (\code{\link[tools]{package_dependencies}}), que são distribuídas com os
#' pacotes usados. Os pacotes da distribuição base do R (prioridade `base`, como `stats` e
#' `utils`) são excluídos, pois seguem a licença do próprio R. Pacotes ausentes de
#' `packageDb` geram aviso e ficam fora da tabela.
#'
#' A grafia do campo `License` varia entre pacotes para a mesma licença (por exemplo,
#' `MIT + file LICENSE` e `MIT`, ou `GPL (>= 2)` e `GPL-2 | GPL-3`). A normalização
#' remove a referência ao arquivo `LICENSE`, que apenas registra o titular ou
#' complementa os termos de uma licença conhecida, e converte cada alternativa em um
#' identificador no padrão SPDX:
#'
#' | Grafias no `DESCRIPTION` | Licença normalizada |
#' |---|---|
#' | `GPL-2`, `GPL (== 2)` | `GPL-2.0-only` |
#' | `GPL (>= 2)`, `GPL-2 \| GPL-3`, `GPL` | `GPL-2.0-or-later` |
#' | `GPL-3`, `GPL (== 3)` | `GPL-3.0-only` |
#' | `GPL (>= 3)` | `GPL-3.0-or-later` |
#' | `LGPL-2`, `LGPL-2.1`, `LGPL (>= 2)`, `LGPL (>= 2.1)` | `LGPL-2.1-or-later` |
#' | `LGPL-3`, `LGPL (>= 3)` | `LGPL-3.0-or-later` |
#' | `AGPL-3`, `AGPL (>= 3)` | `AGPL-3.0` |
#' | `Apache License`, `Apache License (== 2.0)`, `Apache License (>= 2)` | `Apache-2.0` |
#' | `BSD_2_clause`, `BSD 2-clause License`, `BSD_3_clause` | `BSD-2-Clause`, `BSD-3-Clause` |
#' | `MIT`, `MIT + file LICENSE` | `MIT` |
#' | `MPL-2.0`, `MPL (>= 2)` | `MPL-2.0` |
#' | `CC0`, `Artistic-2.0`, `Unlimited` | `CC0-1.0`, `Artistic-2.0`, `Unlimited` |
#' | somente `file LICENSE` | `Licença própria (file LICENSE)` |
#'
#' Alternativas (`|`) distintas após a normalização são mantidas, em ordem alfabética,
#' separadas por ` | `. Grafias não previstas são mantidas como declaradas.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(ExportPackageLicenses, code = FALSE),
#'   "ExportPackageLicenses_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(ExportPackageLicenses, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "ExportPackageLicenses_dependencias")`
#'
#' @param packages Vetor de caracteres com os nomes dos pacotes usados, como o retorno de
#'   `pacman::p_loaded()`.
#' @param path Caractere com o caminho do arquivo CSV de saída; a pasta deve existir.
#' @param dependencies Lógico. Inclui as dependências recursivas (padrão: `TRUE`).
#' @param packageDb Matriz de metadados de pacotes com as colunas `Package`, `Version`,
#'   `License`, `Priority`, `Depends`, `Imports` e `LinkingTo`. Com `NULL` (padrão), usa
#'   `installed.packages(fields = "License")`.
#'
#' @returns `data.frame`, invisível, com as colunas `Licenca` (licença normalizada),
#'   `Quantidade` (número de pacotes) e `Pacotes` (`<pacote> v<versão>`, separados por
#'   `; ` e em ordem alfabética), em ordem decrescente de quantidade. O mesmo conteúdo é
#'   gravado em `path`, em UTF-8.
#'
#' @seealso \code{\link[utils]{installed.packages}},
#'   \code{\link[utils]{available.packages}}, \code{\link[tools]{package_dependencies}}
#'
#' @references
#' R Core Team. Writing R Extensions: Licensing.
#' \url{https://cran.r-project.org/doc/manuals/r-release/R-exts.html#Licensing}
#'
#' Linux Foundation. SPDX License List. \url{https://spdx.org/licenses/}
#'
#' @examples
#' \dontrun{
#' ExportPackageLicenses(
#'   packages = pacman::p_loaded(),
#'   path = "apendices/licencas-pacotes.csv"
#' )
#' }
#'
#' @importFrom tools package_dependencies
#' @importFrom utils installed.packages write.csv
#' @export
ExportPackageLicenses <- function(
    packages,
    path,
    dependencies = TRUE,
    packageDb = NULL
){

  ## Validacao
  # Parametros obrigatorios
  if(missing(packages)) ErroParametroNaoInformado("packages")
  if(missing(path)) ErroParametroNaoInformado("path")

  # Metadados dos pacotes: instalados na sessao ou matriz informada
  if(is.null(packageDb)){
    packageDb <- utils::installed.packages(fields = "License")
  }

  # Uma linha por pacote (a primeira biblioteca encontrada prevalece)
  packageDb <- packageDb[!duplicated(packageDb[, "Package"]), , drop = FALSE]
  rownames(packageDb) <- packageDb[, "Package"]

  ## Conjunto de pacotes
  # Pacotes informados e, opcionalmente, as dependencias recursivas obrigatorias
  packageSet <- unique(as.character(packages))
  if(isTRUE(dependencies)){
    dependencyList <- tools::package_dependencies(
      packageSet, db = packageDb, which = c("Depends", "Imports", "LinkingTo"),
      recursive = TRUE
    )
    packageSet <- unique(c(packageSet, unlist(dependencyList, use.names = FALSE)))
  }

  # Exclui o proprio R e os pacotes da distribuicao base, que seguem a licenca do R
  basePackages <- rownames(packageDb)[packageDb[, "Priority"] %in% "base"]
  packageSet <- setdiff(packageSet, c("R", basePackages))

  # Pacotes sem metadados geram aviso e ficam fora da tabela
  missingPackages <- setdiff(packageSet, rownames(packageDb))
  if(length(missingPackages) > 0L){
    warning("Pacotes sem metadados de licença: ", paste(sort(missingPackages), collapse = ", "),
            call. = FALSE)
  }
  packageSet <- sort(intersect(packageSet, rownames(packageDb)))

  ## Normalizacao das licencas
  # Regras aplicadas a cada alternativa da licenca, na ordem: a primeira que corresponde
  # define o identificador SPDX
  licenseRules <- data.frame(
    pattern = c(
      "^GPL-2(\\.0)?$|^GPL \\(== ?2(\\.0)?\\)$",
      "^GPL \\(>= ?2(\\.0|\\.1)?\\)$|^GPL$",
      "^GPL-3(\\.0)?$|^GPL \\(== ?3(\\.0)?\\)$",
      "^GPL \\(>= ?3(\\.0)?\\)$",
      "^LGPL-2(\\.0|\\.1)?$|^LGPL \\(>= ?2(\\.0|\\.1)?\\)$|^LGPL$",
      "^LGPL-3(\\.0)?$|^LGPL \\(>= ?3(\\.0)?\\)$",
      "^AGPL-3(\\.0)?$|^AGPL \\(>= ?3\\)$|^AGPL$",
      "^Apache License( 2\\.0| \\((==|>=) ?2(\\.0)?\\)| version 2\\.0)?$|^Apache-2\\.0$",
      "^BSD[ _-]2[ _-]clause( License)?$",
      "^BSD[ _-]3[ _-]clause( License)?$",
      "^MIT$",
      "^MPL-2\\.0$|^MPL \\(>= ?2(\\.0)?\\)$|^MPL$",
      "^CC0$",
      "^Artistic-2\\.0$",
      "^Unlimited$"
    ),
    label = c(
      "GPL-2.0-only", "GPL-2.0-or-later", "GPL-3.0-only", "GPL-3.0-or-later",
      "LGPL-2.1-or-later", "LGPL-3.0-or-later", "AGPL-3.0", "Apache-2.0",
      "BSD-2-Clause", "BSD-3-Clause", "MIT", "MPL-2.0", "CC0-1.0", "Artistic-2.0",
      "Unlimited"
    )
  )

  # Licenca normalizada de cada pacote
  licenseLabels <- vapply(packageDb[packageSet, "License"], function(licenseText){

    # Remove a referencia ao arquivo LICENSE, que registra o titular da licenca
    alternatives <- trimws(strsplit(licenseText, "|", fixed = TRUE)[[1L]])
    alternatives <- trimws(sub("\\s*\\+\\s*file LICEN[CS]E$", "", alternatives))
    alternatives <- alternatives[nzchar(alternatives)]

    # O arquivo LICENSE como alternativa a uma licenca conhecida apenas complementa os
    # termos e e descartado; sozinho, indica licenca propria do pacote
    licenseFile <- grepl("^file LICEN[CS]E$", alternatives)
    if(any(licenseFile) && !all(licenseFile)) alternatives <- alternatives[!licenseFile]
    alternatives[grepl("^file LICEN[CS]E$", alternatives)] <- "Licença própria (file LICENSE)"

    # Identificador SPDX de cada alternativa; grafias nao previstas sao mantidas
    normalized <- vapply(alternatives, function(alternative){
      ruleIndex <- which(vapply(licenseRules$pattern, grepl, logical(1L), x = alternative,
                                ignore.case = TRUE))
      if(length(ruleIndex) == 0L) alternative else licenseRules$label[ruleIndex[1L]]
    }, character(1L), USE.NAMES = FALSE)

    # Alternativas GPL-2.0-only e GPL-3.0-only juntas equivalem a GPL-2.0-or-later
    if(all(c("GPL-2.0-only", "GPL-3.0-only") %in% normalized)){
      normalized <- c(setdiff(normalized, c("GPL-2.0-only", "GPL-3.0-only")), "GPL-2.0-or-later")
    }
    paste(sort(unique(normalized)), collapse = " | ")
  }, character(1L), USE.NAMES = FALSE)

  ## Agrupamento por licenca
  # Pacotes no formato <pacote> v<versao>, em ordem alfabetica dentro de cada licenca
  packageLabels <- paste0(packageSet, " v", packageDb[packageSet, "Version"])
  groupedPackages <- split(packageLabels, licenseLabels)
  licenseTable <- data.frame(
    Licenca = names(groupedPackages),
    Quantidade = lengths(groupedPackages),
    Pacotes = vapply(groupedPackages, function(labels){
      paste(labels[order(tolower(labels))], collapse = "; ")
    }, character(1L)),
    row.names = NULL
  )

  # Licencas mais frequentes primeiro; empates em ordem alfabetica
  licenseTable <- licenseTable[order(-licenseTable$Quantidade, licenseTable$Licenca), ]
  rownames(licenseTable) <- NULL

  ## Gravacao
  # CSV em UTF-8, sem nomes de linha
  utils::write.csv(licenseTable, path, row.names = FALSE, fileEncoding = "UTF-8")

  # Retorna a tabela sem imprimir no console
  return(invisible(licenseTable))
}
