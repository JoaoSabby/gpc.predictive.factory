#' @title Carregar as Opções da Predictive Factory no Catálogo em Memória
#'
#' @usage
#' SetOptions(
#'   arquivoOpcoes = file.path(Sys.getenv("DirProjetos"), "gpc.predictive.factory",
#'     "Sources", "options.yaml")
#' )
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Lê o arquivo `Sources/options.yaml` e grava as opções `predy_*` na tabela
#' `im.ML_LIBRARY_OPTION`, no banco em memória servido pelo Quack, de onde todos os
#' processos da execução as leem por `GetOption()`.
#'
#' @details
#' A tabela é recriada a cada chamada, com uma linha por opção:
#'
#' | Coluna | Tipo | Conteúdo |
#' |---|---|---|
#' | `OPTION_KEY` | `VARCHAR` (chave primária) | nome da opção (`predy_*`) |
#' | `OPTION_VALUE` | `JSON` | valor da opção: escalar, vetor ou lista |
#' | `OPTION_DESCRIPTION` | `VARCHAR` | descrição em Markdown |
#'
#' O tipo `JSON` representa, em uma única coluna, escalares, vetores e listas nomeadas, e
#' é lido do mesmo modo por R, Python ou Julia. Dois valores `null` do arquivo são
#' resolvidos antes da gravação:
#'
#' - `predy_threads_limit`: recebe a opção corporativa `getOption("threads_limit")`;
#' - `predy_tune_threads_inner`: recebe
#'     \eqn{\lfloor (\text{threads\_limit} - 2) / \text{tune\_num\_folds} \rfloor}.
#'
#' A função deve ser chamada depois de `CheckExecutionContext_IM()`, que pode remover as
#' tabelas de `im`, e antes de `targets::tar_make()`.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(SetOptions, prefix = "##", code = FALSE,
#'   narrow = TRUE), "SetOptions_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(SetOptions, max_depth = 2,
#'   show_imports = "packages", lines = FALSE), "SetOptions_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.2.0 do projeto, em estágio homologado. Substitui
#' `DefineOptions()` e o pacote `options`.
#'
#' @section Efeitos Colaterais:
#' - recria a tabela `im.ML_LIBRARY_OPTION`.
#'
#' @param arquivoOpcoes Caminho do arquivo YAML de opções (padrão:
#'   `Sources/options.yaml` da pasta `gpc.predictive.factory`).
#'
#' @returns Vetor de caracteres com as chaves gravadas, invisível.
#'
#' @family Configuração
#'
#' @seealso \code{\link{GetOption}}, \code{\link{SetOption}},
#'   \code{\link{RunPipeline}}, \code{\link{CheckExecutionContext_IM}}
#'
#' @references
#' YAML Language Development Team. YAML Ain't Markup Language, versão 1.2.2.
#' \url{https://yaml.org/spec/1.2.2/}
#'
#' IETF. RFC 8259: The JavaScript Object Notation (JSON) Data Interchange Format.
#' \url{https://www.rfc-editor.org/rfc/rfc8259}
#'
#' DuckDB. JSON Type. \url{https://duckdb.org/docs/data/json/json_type}
#'
#' @examples
#' \dontrun{
#' SetOptions()
#' GetOption("predy_engine_model")
#' }
#'
#' @importFrom yaml read_yaml
#' @importFrom jsonlite toJSON
#' @importFrom DBI dbExecute
#'
#' @export
SetOptions <- function(
  arquivoOpcoes = file.path(Sys.getenv("DirProjetos"), "gpc.predictive.factory", "Sources", "options.yaml")
){
  ## Leitura do arquivo de opcoes
  # Uma entrada por opcao, com value e description
  opcoes <- yaml::read_yaml(arquivoOpcoes)

  ## Valores calculados
  # Limite de threads definido pela opcao corporativa
  if(is.null(opcoes$predy_threads_limit$value)){
    opcoes$predy_threads_limit$value <- getOption("threads_limit")
  }
  # Threads do nivel interno do tuning, a partir do limite e do numero de folds
  if(is.null(opcoes$predy_tune_threads_inner$value)){
    opcoes$predy_tune_threads_inner$value <- as.integer(
      floor((opcoes$predy_threads_limit$value - 2L) / opcoes$predy_tune_num_folds$value)
    )
  }

  ## Tabela de opcoes no catalogo im
  # Recriada a cada execucao
  DBI::dbExecute(
    conn = DuckdbConnection(),
    statement = paste(
      "CREATE OR REPLACE TABLE im.ML_LIBRARY_OPTION",
      "(OPTION_KEY VARCHAR PRIMARY KEY, OPTION_VALUE JSON, OPTION_DESCRIPTION VARCHAR)"
    )
  )

  ## Gravacao das opcoes
  # Valores serializados em JSON; listas nomeadas viram objetos
  # Um comando por opcao, com os valores como literais (o Quack nao aceita parametros)
  purrr::walk(
    .x = DuckdbBindParams("INSERT INTO im.ML_LIBRARY_OPTION VALUES (?, ?, ?)", list(
      names(opcoes),
      vapply(
        X = opcoes,
        FUN = function(opcao) as.character(jsonlite::toJSON(opcao$value, auto_unbox = TRUE, null = "null", digits = NA)),
        FUN.VALUE = character(1L)
      ),
      vapply(
        X = opcoes,
        FUN = function(opcao) if(is.null(opcao$description)) "" else opcao$description,
        FUN.VALUE = character(1L)
      )
    )),
    .f = \(comando) DBI::dbExecute(conn = DuckdbConnection(), statement = comando)
  )

  ## Retorno
  # Chaves gravadas
  return(invisible(names(opcoes)))
}
####
## Fim
#
