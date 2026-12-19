#' @title Excluir a Última Execução de um Contexto de Modelo
#'
#' @usage
#' DeleteModelRun(
#'   targetModel,
#'   predictionHorizon,
#'   summaryWindow,
#'   landmarkWindow
#' )
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Exclui do Oracle Database e do DuckDB nativo (`dk`) a execução mais recente de um
#' contexto de modelo (target, horizonte preditivo, summary window e landmark window),
#' permitindo reprocessá-la. Gerações de features são excluídas apenas quando nenhuma
#' outra execução as utiliza.
#'
#' @details
#' Somente a última `DATA_REFERENCIA` do contexto pode ser excluída: excluir uma
#' execução intermediária quebraria a cadeia do hyperparameter tuning, pois
#' `TuneModelInitialGrid()` usa o histórico do mês anterior como grade inicial.
#'
#' Ordem de exclusão, conforme as chaves estrangeiras:
#'
#' 1. `ML_MODEL_PREDICTION`, `ML_MODEL_ARTIFACT`, `ML_MODEL_TARGET` e
#'     `ML_MODEL_REGISTRY` do modelo.
#' 1. Para cada geração de features usada pelo modelo (treino e predição), se nenhum
#'     outro registro, target ou predição a referencia: `ML_FEATURE_LINEAGE`,
#'     `ML_FEATURE_STORE` e `ML_FEATURE_GENERATION`.
#'
#' As exclusões são feitas primeiro no Oracle, pela conexão de `ConexaoDB()`, e depois
#' em `dk`, pela conexão de `DuckdbConnection()`. Os identificadores são lidos de `dk`,
#' que espelha o Oracle e contém também execuções ainda não disponibilizadas.
#'
#' ::: {.callout-warning}
#' **Operação irreversível:** os registros excluídos não podem ser recuperados pela
#' Predictive Factory. A função informa o modelo localizado antes de excluir.
#' :::
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(DeleteModelRun, prefix = "##", code = FALSE,
#'   narrow = TRUE), "DeleteModelRun_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(DeleteModelRun, max_depth = 2,
#'   show_imports = "packages", lines = FALSE), "DeleteModelRun_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.2.0 do projeto, em estágio homologado.
#'
#' @section Efeitos Colaterais:
#' - cria e remove o arquivo `predictive_factory.lock`, como `RunPipeline()`, para não
#'   excluir dados durante uma learning task em andamento;
#' - exclui linhas das tabelas `ML_*` do Oracle Database e do catálogo `dk`.
#'
#' @param targetModel Nome do target, em maiúsculas (ex.: `"OF_INFLOW_AUTHORISED"`).
#' @param predictionHorizon Inteiro com o horizonte preditivo, em meses.
#' @param summaryWindow Inteiro com a summary window, em meses.
#' @param landmarkWindow Inteiro com a landmark window, em meses.
#'
#' @returns Lista, invisível, com `modelRegistry`, `dataReferencia` e as gerações
#'   excluídas (`featureGeneration`).
#'
#' @family Fluxo de Dados
#'
#' @seealso \code{\link{DeployOracle}}, \code{\link{TuneModelInitialGrid}},
#'   \code{\link{RunPipeline}}
#'
#' @references
#' Oracle. Database SQL Language Reference 19c: DELETE.
#' \url{https://docs.oracle.com/en/database/oracle/oracle-database/19/sqlrf/DELETE.html}
#'
#' @examples
#' \dontrun{
#' DeleteModelRun(
#'   targetModel = "OF_INFLOW_AUTHORISED",
#'   predictionHorizon = 3L,
#'   summaryWindow = 6L,
#'   landmarkWindow = 36L
#' )
#' }
#'
#' @importFrom cli cli_alert_info cli_alert_warning
#' @importFrom DBI dbCommit dbExecute dbGetQuery
#' @importFrom glue glue
#' @importFrom purrr walk
#'
#' @export
DeleteModelRun <- function(
    targetModel,
    predictionHorizon,
    summaryWindow,
    landmarkWindow
){
  ## Execucao exclusiva da Predictive Factory
  # Impede a exclusao durante uma learning task em andamento
  arquivoLock <- CreatePipelineLock(
    descricao = c("exclusao: DeleteModelRun", paste("targetModel:", targetModel))
  )
  # Libera o lock ao final, com sucesso ou com erro
  on.exit(unlink(arquivoLock), add = TRUE)

  ## Localizacao da ultima execucao do contexto
  # Registro mais recente para o target, horizonte e janelas
  modelo <- DBI::dbGetQuery(
    conn = DuckdbConnection(),
    statement = DuckdbBindParams("
      SELECT r.ID_ML_MODEL_REGISTRY, r.DATA_REFERENCIA
      FROM dk.ML_MODEL_REGISTRY r
      JOIN dk.ML_FEATURE_GENERATION g USING (ID_ML_FEATURE_GENERATION)
      WHERE r.TARGET_MODEL = ? AND r.PREDICTION_HORIZON = ?
        AND g.SUMMARY_WINDOW = ? AND g.LANDMARK_WINDOW = ?
      ORDER BY r.DATA_REFERENCIA DESC
      LIMIT 1
    ", list(toupper(targetModel), as.integer(predictionHorizon), as.integer(summaryWindow), as.integer(landmarkWindow)))
  )
  # Encerra sem acao quando nao ha execucao registrada para o contexto
  if(nrow(modelo) == 0L){
    cli::cli_alert_warning("Nenhuma execucao encontrada para {.val {targetModel}}")
    return(invisible(NULL))
  }
  # Identificador do modelo a excluir e aviso no console
  idModelo <- as.integer(modelo$ID_ML_MODEL_REGISTRY[1L])
  cli::cli_alert_info("Excluindo o modelo {.val {idModelo}} de {.val {modelo$DATA_REFERENCIA[1L]}}")

  ## Geracoes de features usadas pelo modelo
  # Treino (registro) e predicao (predicoes)
  idsGeracao <- DBI::dbGetQuery(
    conn = DuckdbConnection(),
    statement = DuckdbBindParams("
      SELECT ID_ML_FEATURE_GENERATION FROM dk.ML_MODEL_REGISTRY WHERE ID_ML_MODEL_REGISTRY = ?
      UNION
      SELECT DISTINCT ID_ML_FEATURE_GENERATION FROM dk.ML_MODEL_PREDICTION WHERE ID_ML_MODEL_REGISTRY = ?
    ", list(idModelo, idModelo))
  )$ID_ML_FEATURE_GENERATION

  ## Destinos da exclusao
  # Oracle sem prefixo e DuckDB nativo com o catalogo dk
  # (o ROracle nao confirma DML automaticamente; o DuckDB confirma cada comando)
  destinos <- list(
    list(conexao = ConexaoDB(), prefixo = "", confirmar = TRUE),
    list(conexao = DuckdbConnection(), prefixo = "dk.", confirmar = FALSE)
  )
  # Tabelas do modelo na ordem inversa das chaves estrangeiras
  tabelasModelo <- c("ML_MODEL_PREDICTION", "ML_MODEL_ARTIFACT", "ML_MODEL_TARGET", "ML_MODEL_REGISTRY")

  ## Exclusao nos destinos
  # Modelo e geracoes sem outro uso
  excluidasPorDestino <- lapply(destinos, function(destino){
    # Registros do modelo
    purrr::walk(tabelasModelo, function(tabela){
      DBI::dbExecute(
        conn = destino$conexao,
        statement = glue::glue("DELETE FROM {destino$prefixo}{tabela} WHERE ID_ML_MODEL_REGISTRY = {idModelo}")
      )
    })
    # Geracoes sem outra referencia
    excluida <- vapply(idsGeracao, function(idGeracao){
      emUso <- DBI::dbGetQuery(
        conn = destino$conexao,
        statement = glue::glue("
          SELECT COUNT(*) AS N FROM (
            SELECT ID_ML_FEATURE_GENERATION FROM {destino$prefixo}ML_MODEL_REGISTRY WHERE ID_ML_FEATURE_GENERATION = {idGeracao}
            UNION ALL
            SELECT ID_ML_FEATURE_GENERATION FROM {destino$prefixo}ML_MODEL_TARGET WHERE ID_ML_FEATURE_GENERATION = {idGeracao}
            UNION ALL
            SELECT ID_ML_FEATURE_GENERATION FROM {destino$prefixo}ML_MODEL_PREDICTION WHERE ID_ML_FEATURE_GENERATION = {idGeracao}
          ) USO
        ")
      )[[1L]][1L]
      if(as.numeric(emUso) > 0) return(FALSE)
      # Tabelas da geracao na ordem inversa das chaves estrangeiras
      purrr::walk(c("ML_FEATURE_LINEAGE", "ML_FEATURE_STORE", "ML_FEATURE_GENERATION"), function(tabela){
        DBI::dbExecute(
          conn = destino$conexao,
          statement = glue::glue("DELETE FROM {destino$prefixo}{tabela} WHERE ID_ML_FEATURE_GENERATION = {idGeracao}")
        )
      })
      TRUE
    }, logical(1L))
    # Confirma as exclusoes no Oracle
    if(destino$confirmar) DBI::dbCommit(destino$conexao)
    as.integer(idsGeracao[excluida])
  })
  # Consolida as geracoes excluidas em todos os destinos (vetor vazio quando nenhuma)
  geracoesExcluidas <- unique(unlist(excluidasPorDestino))
  if(is.null(geracoesExcluidas)) geracoesExcluidas <- integer(0L)

  ## Retorno
  # Retorna o modelo e as geracoes excluidas
  return(invisible(list(
    modelRegistry = idModelo,
    dataReferencia = modelo$DATA_REFERENCIA[1L],
    featureGeneration = geracoesExcluidas
  )))
}
####
## Fim
#
