#' @title Ler uma Opção da Predictive Factory
#'
#' @usage
#' GetOption(key)
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Retorna o valor de uma opção `predy_*` gravada por `SetOptions()` na tabela
#' `im.ML_LIBRARY_OPTION`.
#'
#' @details
#' O valor é lido da coluna `OPTION_VALUE` (JSON) e convertido para R por
#' `jsonlite::fromJSON(simplifyVector = TRUE)`:
#'
#' | JSON | R |
#' |---|---|
#' | número inteiro | `integer` |
#' | número com decimais | `numeric` |
#' | texto | `character` |
#' | `true` / `false` | `logical` |
#' | vetor (`[...]`) | vetor atômico |
#' | objeto (`{...}`) | lista nomeada |
#'
#' A leitura ocorre pelo servidor Quack, de modo que o processo principal e os workers
#' do `crew` veem o mesmo valor. A chave inexistente interrompe a chamada.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(GetOption, prefix = "##", code = FALSE,
#'   narrow = TRUE), "GetOption_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(GetOption, max_depth = 2,
#'   show_imports = "packages", lines = FALSE), "GetOption_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.2.0 do projeto, em estágio homologado.
#'
#' @param key Nome da opção (vetor de caracteres de comprimento 1), por exemplo
#'   `"predy_engine_model"`.
#'
#' @returns Valor da opção convertido para R.
#'
#' @family Configuração
#'
#' @seealso \code{\link{SetOptions}}, \code{\link{SetOption}}
#'
#' @references
#' Ooms, J. (2014). The jsonlite Package: A Practical and Consistent Mapping Between
#' JSON Data and R Objects. arXiv:1403.2805. \url{https://arxiv.org/abs/1403.2805}
#'
#' DuckDB. JSON Type. \url{https://duckdb.org/docs/data/json/json_type}
#'
#' @examples
#' \dontrun{
#' GetOption("predy_tune_num_folds")
#' GetOption("predy_balance_class")$method
#' }
#'
#' @importFrom DBI dbGetQuery
#' @importFrom jsonlite fromJSON
#'
#' @export
GetOption <- function(key){
  ## Leitura do valor
  # Valor JSON como texto
  valor <- DBI::dbGetQuery(
    conn = DuckdbConnection(),
    statement = DuckdbBindParams("SELECT CAST(OPTION_VALUE AS VARCHAR) AS OPTION_VALUE FROM im.ML_LIBRARY_OPTION WHERE OPTION_KEY = ?", list(key))
  )$OPTION_VALUE

  ## Validacao
  # Opcao inexistente
  if(length(valor) == 0L){
    stop("Opcao inexistente em im.ML_LIBRARY_OPTION: ", key, call. = FALSE)
  }

  ## Retorno
  # Valor convertido para R
  return(jsonlite::fromJSON(valor, simplifyVector = TRUE))
}
####
## Fim
#
