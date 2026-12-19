#' @title Garantir que o DuckDB em Memória Pertence à Execução
#'
#' @usage
#' CheckExecutionContext_IM(idModel, storePath)
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Verifica, antes do `tar_make()`, se o catálogo `im` guarda as publicações do mesmo
#' modelo. Se guarda, a execução é uma retomada e `im` é preservado; caso contrário, `im`
#' é limpo, recebe a marca do modelo e o store do `targets` é invalidado, para que todos
#' os nodes sejam refeitos.
#'
#' @details
#' O `targets` não refaz um node concluído cujas dependências não mudaram. As publicações
#' em `im` são efeitos colaterais desses nodes: se `im` fosse esvaziado ao retomar uma
#' execução interrompida, os nodes já concluídos seriam pulados e as suas linhas não
#' voltariam a `im`. A marca `im.RUN_CONTEXT` (`ID_MODEL`, `CREATED_AT`) resolve os três
#' casos:
#'
#' | Situação | Ação |
#' |---|---|
#' | `im.RUN_CONTEXT` com o mesmo `idModel` | retomada: preserva `im` e o store |
#' | `im.RUN_CONTEXT` de outro modelo | remove as tabelas de `im`, grava a nova marca e invalida o store |
#' | `im` sem marca (primeira execução ou banco em memória reiniciado) | idem |
#'
#' A invalidação usa `targets::tar_invalidate()` sobre todos os nodes, apenas quando o
#' store já tem metadados. `DropTables_ML_IM()`, ao fim de uma execução concluída, remove
#' também a marca.
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.2.0 do projeto, em estágio homologado.
#'
#' @section Efeitos Colaterais:
#' - pode remover as tabelas de `im`, criar `im.RUN_CONTEXT` e invalidar o store.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(CheckExecutionContext_IM, prefix = "##", code = FALSE, narrow = TRUE),
#'   "CheckExecutionContext_IM_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(CheckExecutionContext_IM, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "CheckExecutionContext_IM_dependencias")`
#'
#' @param idModel Identificador do modelo na execução (`modelRunConfig$idModel`).
#' @param storePath Caminho do store do `targets` (`modelRunConfig$paths$modelPath`).
#'
#' @returns Lógico, invisível: `TRUE` quando a execução é uma retomada.
#'
#' @family Fluxo de Dados
#'
#' @seealso \code{\link{RunPipeline}}, \code{\link{CreateMemoryTables}},
#'   \code{\link{DropTables_ML_IM}}, \code{\link[targets]{tar_invalidate}}
#'
#' @references
#' Landau, W. M. (2021). The targets R package: a dynamic Make-like function-oriented
#' pipeline toolkit for reproducibility and high-performance computing. Journal of Open
#' Source Software, 6(57), 2959.
#' \url{https://doi.org/10.21105/joss.02959}
#'
#' @examples
#' \dontrun{
#' CheckExecutionContext_IM(modelRunConfig$idModel, modelRunConfig$paths$modelPath)
#' }
#'
#' @importFrom DBI dbExecute dbGetQuery
#' @importFrom targets tar_invalidate
#' @importFrom tidyselect everything
#'
#' @export
CheckExecutionContext_IM <- function(idModel, storePath){
  ## Marca atual do catalogo im
  # Modelo dono das publicacoes em im, quando houver
  existeMarca <- "RUN_CONTEXT" %in% DBI::dbGetQuery(
    conn = DuckdbConnection(),
    statement = "SELECT table_name FROM duckdb_tables() WHERE database_name = 'im'"
  )$table_name
  # Modelo registrado na marca de contexto de im, quando a marca existe
  modeloAtual <- if(existeMarca){
    DBI::dbGetQuery(conn = DuckdbConnection(), statement = "SELECT ID_MODEL FROM im.RUN_CONTEXT")$ID_MODEL
  } else {
    character(0L)
  }
  # A execucao e uma retomada quando a marca pertence ao mesmo modelo
  retomada <- identical(as.character(modeloAtual), as.character(idModel))

  ## Nova execucao
  # Limpa im, grava a marca e invalida o store
  if(!retomada){
    DropTables_ML_IM()
    DBI::dbExecute(
      conn = DuckdbConnection(),
      statement = DuckdbBindParams("CREATE TABLE im.RUN_CONTEXT AS SELECT CAST(? AS VARCHAR) AS ID_MODEL, current_timestamp AS CREATED_AT", list(as.character(idModel)))
    )
    if(dir.exists(file.path(storePath, "meta"))){
      targets::tar_invalidate(names = tidyselect::everything(), store = storePath)
    }
  }

  ## Retorno
  # Indica se a execucao e uma retomada
  return(invisible(retomada))
}
####
## Fim
#
