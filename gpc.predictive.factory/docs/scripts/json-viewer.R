#' @title Gerar o Visualizador de Contratos em JSON
#'
#' @description
#' Monta `widgets/json_viewer.html`, componente interativo que mostra, como árvore
#' recolhível, o meta-contrato, o contrato `SELECT_FEATURES_FILTER` e um objeto de
#' exemplo. Os documentos são embutidos na página, que funciona sem servidor.
#'
#' @details
#' Entradas: `widgets/src/json_viewer_template.html`, os contratos em
#' `../Sources` (pasta `gpc.predictive.factory`) e o exemplo em
#' `widgets/src/exemplo_select_features_filter.json`. O marcador `__DADOS__` do modelo é
#' substituído por um objeto JSON com os três documentos. Uso, na pasta do livro (`gpc.predictive.factory/docs`):
#'
#' ```bash
#' Rscript scripts/json-viewer.R
#' ```
#'
#' @references
#' JSON Schema. Draft 2020-12.
#' https://json-schema.org/draft/2020-12
#'
#' @md
#'
#' @author
#' {{< include /docs/authors.qmd >}}

# Leitura dos documentos
fontes <- "../Sources"
documentos <- list(
  "Meta-contrato v2" = jsonlite::read_json(file.path(fontes, "predictive_factory_artifact_contract_compound_schema_v2.json")),
  "Contrato SELECT_FEATURES_FILTER" = jsonlite::read_json(file.path(fontes, "SELECT_FEATURES_FILTER.json")),
  "Objeto (exemplo)" = jsonlite::read_json("widgets/src/exemplo_select_features_filter.json")
)

# Serializacao sem quebra de linha, com escape do fechamento de script
dados <- as.character(jsonlite::toJSON(documentos, auto_unbox = TRUE, null = "null", digits = NA))
dados <- gsub("</", "<\\\\/", dados, fixed = TRUE)

# Substituicao do marcador no modelo e gravacao
modelo <- readLines("widgets/src/json_viewer_template.html", encoding = "UTF-8")
pagina <- sub("__DADOS__", dados, modelo, fixed = TRUE)
writeLines(enc2utf8(pagina), "widgets/json_viewer.html", useBytes = TRUE)
