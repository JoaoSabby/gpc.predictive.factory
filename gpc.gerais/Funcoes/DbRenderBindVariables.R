#' @title Trocar as Bind Variables de uma Query pelos Literais dos Valores
#'
#' @usage
#' DbRenderBindVariables(queryConteudo, bindVariables)
#'
#' @description
#' Troca cada placeholder `:nome` de `DbBindVariables()` pelo literal SQL do valor da
#' coluna `nome` de `bindVariables` (`DbRenderLiteral()`). Serve aos comandos em que o
#' Oracle não aceita bind variable ou que são executados fora do bloco PL/SQL: o
#' `CREATE TABLE ... AS SELECT ... WHERE 1 = 0` que define a estrutura da tabela
#' (ORA-01027) e a consulta das categorias de `DbPivotWider()`.
#'
#' @details
#' O placeholder é reconhecido apenas quando o nome não continua em letra, dígito ou
#' `_`, de modo que `:dataFeature` não altera `:dataFeatureEnd`. Placeholders sem
#' coluna correspondente permanecem no texto.
#'
#' @section Funções Chamadas:
#' ```{mermaid}
#' flowchart LR
#'   DbRenderBindVariables --> DbRenderLiteral
#'   DbRenderBindVariables --> str_replace_all
#' ```
#'
#' @param queryConteudo Vetor de caracteres de comprimento 1 com o SQL renderizado.
#' @param bindVariables `tibble` de uma linha, com uma coluna por variável.
#'
#' @returns Vetor de caracteres de comprimento 1 com o SQL e os literais no lugar dos
#'   placeholders.
#'
#' @examples
#' \dontrun{
#' DbRenderBindVariables(
#'   queryConteudo = "SELECT * FROM T WHERE DATA_REFERENCIA = :dataFeatures",
#'   bindVariables = tibble::tibble(dataFeatures = as.Date("2026-08-01"))
#' )
#' # "SELECT * FROM T WHERE DATA_REFERENCIA = DATE '2026-08-01'"
#' }
#'
#' @seealso `DbBindVariables()`, `DbRenderLiteral()`, `DbCreateTableMemoryFromQuery()`
#'
#' @importFrom purrr reduce
#' @importFrom stringr str_c str_replace_all regex
#'
#' @export
DbRenderBindVariables <- function(queryConteudo, bindVariables){

  ## Troca dos placeholders
  # Cada coluna troca o seu placeholder pelo literal do primeiro valor
  # A funcao de substituicao impede que o literal seja lido como referencia de grupo
  queryConteudo <- purrr::reduce(
    .x = names(bindVariables),
    .f = \(texto, nome){
      literalSql <- DbRenderLiteral(bindVariables[[nome]][1L])
      stringr::str_replace_all(
        string = texto,
        pattern = stringr::regex(stringr::str_c(":", nome, "(?![A-Za-z0-9_])")),
        replacement = \(placeholder) rep(literalSql, length(placeholder))
      )
    },
    .init = queryConteudo
  )

  # Retorna o SQL com os literais
  return(queryConteudo)
}
####
## Fim
#
