#' @title Alterar uma Opção da Predictive Factory durante a Execução
#'
#' @usage
#' SetOption(key, value, description = NULL)
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Grava ou substitui o valor de uma opção na tabela `im.ML_LIBRARY_OPTION`. A alteração
#' vale para todos os processos da execução corrente e é descartada na próxima chamada de
#' `SetOptions()`.
#'
#' @details
#' O valor é serializado em JSON por `jsonlite::toJSON(auto_unbox = TRUE)` e gravado por
#' `INSERT OR REPLACE`. Quando `description` é `NULL`, a descrição já existente é
#' mantida. Para alterar o padrão de forma permanente, edite `Sources/options.yaml`.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(SetOption, prefix = "##", code = FALSE,
#'   narrow = TRUE), "SetOption_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(SetOption, max_depth = 2,
#'   show_imports = "packages", lines = FALSE), "SetOption_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.2.0 do projeto, em estágio homologado.
#'
#' @section Efeitos Colaterais:
#' - grava ou substitui uma linha de `im.ML_LIBRARY_OPTION`.
#'
#' @param key Nome da opção (vetor de caracteres de comprimento 1).
#' @param value Valor da opção: escalar, vetor atômico ou lista nomeada.
#' @param description Descrição em Markdown; `NULL` (padrão) mantém a descrição atual.
#'
#' @returns O valor gravado, invisível.
#'
#' @family Configuração
#'
#' @seealso \code{\link{SetOptions}}, \code{\link{GetOption}}
#'
#' @references
#' DuckDB. INSERT Statement: INSERT OR REPLACE.
#' \url{https://duckdb.org/docs/sql/statements/insert}
#'
#' @examples
#' \dontrun{
#' SetOption("predy_tune_debug", TRUE)
#' }
#'
#' @importFrom DBI dbExecute
#' @importFrom jsonlite toJSON
#'
#' @export
SetOption <- function(key, value, description = NULL){
  ## Gravacao
  # Mantem a descricao atual quando nao informada
  DBI::dbExecute(
    conn = DuckdbConnection(),
    statement = DuckdbBindParams(paste(
      "INSERT OR REPLACE INTO im.ML_LIBRARY_OPTION",
      "SELECT ?, ?, COALESCE(?, (SELECT OPTION_DESCRIPTION FROM im.ML_LIBRARY_OPTION WHERE OPTION_KEY = ?), '')"
    ), list(
      key,
      as.character(jsonlite::toJSON(value, auto_unbox = TRUE, null = "null", digits = NA)),
      if(is.null(description)) NA_character_ else description,
      key
    ))
  )

  ## Retorno
  # Valor gravado
  return(invisible(value))
}
####
## Fim
#
