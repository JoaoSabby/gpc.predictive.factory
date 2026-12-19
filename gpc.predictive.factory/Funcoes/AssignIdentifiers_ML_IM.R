#' @title Atribuir os Identificadores Definitivos às Publicações da Execução
#'
#' @usage
#' AssignIdentifiers_ML_IM()
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Troca, nas tabelas `ML_*` do banco em memória (`im`), os identificadores provisórios
#' da execução pelos identificadores definitivos, obtidos das sequences do banco nativo
#' do DuckDB (`dk`), e devolve esses identificadores.
#'
#' @details
#' Durante o `tar_make()`, as funções `Publish_ML_*` gravam em `im` com identificadores
#' provisórios: `0` para o modelo e `-AAAAMM` para cada geração de features. Antes dos
#' deploys, esta função os substitui:
#'
#' 1. **Gerações de features**: para cada geração provisória, procura a chave natural
#'     (`DATA_REFERENCIA`, `LANDMARK_WINDOW`, `SUMMARY_WINDOW`) em `dk`; se existe,
#'     reaproveita o identificador; se não existe, obtém um novo de
#'     `dk.SEQ_ML_FEATURE_GENERATION`.
#' 1. **Modelo**: obtém o identificador de `dk.SEQ_ML_MODEL_REGISTRY`.
#' 1. **Troca em `im`**: atualiza, em uma única transação de `im`, a geração em
#'     `ML_FEATURE_GENERATION`, `ML_FEATURE_LINEAGE`, `ML_FEATURE_STORE`,
#'     `ML_MODEL_REGISTRY`, `ML_MODEL_TARGET` e `ML_MODEL_PREDICTION`, e o modelo em
#'     `ML_MODEL_REGISTRY`, `ML_MODEL_TARGET`, `ML_MODEL_ARTIFACT` e
#'     `ML_MODEL_PREDICTION`. A troca usa um mapa provisório → definitivo escrito como
#'     `VALUES`.
#'
#' As chamadas a `nextval()` ficam fora da transação de `im`, pois o DuckDB permite que
#' uma transação grave em um único banco anexado e avançar uma sequence é uma escrita em
#' `dk`. Uma sequence avançada e não usada deixa um intervalo na numeração, sem outro
#' efeito.
#'
#' O cliente Quack não expõe as sequences do servidor no catálogo `dk`. Por isso,
#' `nextval()` é executado no próprio servidor de `dk` por `quack_query()`, com o endereço
#' de `QUACK_SERVER_ADDRESS_DK` e o token de `QUACK_SERVER_TOKEN`.
#'
#' A função é idempotente: quando `im` já não tem identificadores provisórios (retomada
#' após uma falha nos deploys), apenas devolve os identificadores presentes.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(AssignIdentifiers_ML_IM, prefix = "##", code = FALSE,
#'   narrow = TRUE), "AssignIdentifiers_ML_IM_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(AssignIdentifiers_ML_IM, max_depth = 2,
#'   show_imports = "packages", lines = FALSE), "AssignIdentifiers_ML_IM_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.2.0 do projeto, em estágio homologado; com
#' `DeployDuckdb()` e `DeployOracle()`, substitui `ConsolidateTables_ML()` e
#' `Deploy_ORACLE()`.
#'
#' @section Efeitos Colaterais:
#' - avança as sequences de `dk`;
#' - atualiza os identificadores das tabelas `ML_*` de `im`.
#'
#' @returns Lista com `modelRegistry` (inteiro) e `featureGeneration` (vetor de
#'   inteiros com os identificadores definitivos das gerações da execução).
#'
#' @family Fluxo de Dados
#'
#' @seealso \code{\link{DeployDuckdb}}, \code{\link{DeployOracle}},
#'   \code{\link{RunPipeline}}
#'
#' @references
#' DuckDB Foundation. Sequences: nextval.
#' \url{https://duckdb.org/docs/sql/statements/create_sequence}
#'
#' DuckDB Foundation. UPDATE Statement: Update From Other Table.
#' \url{https://duckdb.org/docs/sql/statements/update}
#'
#' DuckDB Foundation. Transaction Management.
#' \url{https://duckdb.org/docs/sql/statements/transactions}
#'
#' @examples
#' \dontrun{
#' idsDefinitivos <- AssignIdentifiers_ML_IM()
#' }
#'
#' @importFrom DBI dbGetQuery dbExecute dbBegin dbCommit dbRollback dbQuoteString
#' @importFrom glue glue
#' @importFrom purrr pmap_int walk
#'
#' @export
AssignIdentifiers_ML_IM <- function(){
  ## Geracoes provisorias
  # Geracoes de features publicadas na execucao com identificador negativo
  geracoes <- DBI::dbGetQuery(
    conn = DuckdbConnection(),
    statement = "
      SELECT ID_ML_FEATURE_GENERATION AS PROVISORIO, DATA_REFERENCIA, LANDMARK_WINDOW, SUMMARY_WINDOW
      FROM im.ML_FEATURE_GENERATION WHERE ID_ML_FEATURE_GENERATION < 0
    "
  )

  ## Sequences de dk
  # O cliente Quack nao expoe as sequences do servidor no catalogo dk; nextval() e
  # executado no proprio servidor por quack_query(), com o endereco e o token de dk
  sqlNextval <- glue::glue(
    "SELECT ID FROM quack_query({endereco}, 'SELECT nextval(''{{sequence}}'') AS ID', token := {token})",
    endereco = DBI::dbQuoteString(DuckdbConnection(), Sys.getenv("QUACK_SERVER_ADDRESS_DK")),
    token = DBI::dbQuoteString(DuckdbConnection(), Sys.getenv("QUACK_SERVER_TOKEN"))
  )

  ## Identificador definitivo de cada geracao
  # Reaproveita a geracao existente em dk pela chave natural ou usa a sequence
  geracoes$DEFINITIVO <- purrr::pmap_int(
    .l = geracoes[c("DATA_REFERENCIA", "LANDMARK_WINDOW", "SUMMARY_WINDOW")],
    .f = function(DATA_REFERENCIA, LANDMARK_WINDOW, SUMMARY_WINDOW){
      existente <- DBI::dbGetQuery(
        conn = DuckdbConnection(),
        statement = DuckdbBindParams("
          SELECT ID_ML_FEATURE_GENERATION FROM dk.ML_FEATURE_GENERATION
          WHERE DATA_REFERENCIA = ? AND LANDMARK_WINDOW = ? AND SUMMARY_WINDOW = ?
        ", list(DATA_REFERENCIA, LANDMARK_WINDOW, SUMMARY_WINDOW))
      )$ID_ML_FEATURE_GENERATION
      if(length(existente) > 0L){
        return(as.integer(existente[1L]))
      }
      as.integer(DBI::dbGetQuery(
        conn = DuckdbConnection(),
        statement = glue::glue(sqlNextval, sequence = "SEQ_ML_FEATURE_GENERATION")
      )$ID)
    }
  )

  ## Identificador definitivo do modelo
  # Nova sequence somente quando o registro ainda e provisorio
  modeloProvisorio <- DBI::dbGetQuery(
    conn = DuckdbConnection(),
    statement = "SELECT COUNT(*) AS N FROM im.ML_MODEL_REGISTRY WHERE ID_ML_MODEL_REGISTRY = 0"
  )$N > 0
  # Identificador do modelo: proximo valor da sequencia quando o registro e provisorio (0);
  # caso contrario, mantem o identificador ja gravado
  idModelo <- if(modeloProvisorio){
    as.integer(DBI::dbGetQuery(
      conn = DuckdbConnection(),
      statement = glue::glue(sqlNextval, sequence = "SEQ_ML_MODEL_REGISTRY")
    )$ID)
  } else {
    as.integer(DBI::dbGetQuery(
      conn = DuckdbConnection(),
      statement = "SELECT MAX(ID_ML_MODEL_REGISTRY) AS ID FROM im.ML_MODEL_REGISTRY"
    )$ID)
  }

  ## Troca dos identificadores em im
  # Transacao unica em im; desfeita em caso de erro
  DBI::dbBegin(DuckdbConnection())
  transacaoConfirmada <- FALSE
  on.exit(if(!transacaoConfirmada) DBI::dbRollback(DuckdbConnection()), add = TRUE)
  # Mapa provisorio -> definitivo das geracoes (linha sentinela evita VALUES vazio)
  mapaGeracao <- paste0(
    "(VALUES ",
    paste0("(", c(-1L, geracoes$PROVISORIO), ", ", c(-1L, geracoes$DEFINITIVO), ")", collapse = ", "),
    ") AS MAPA(PROVISORIO, DEFINITIVO)"
  )
  # Geracao nas tabelas que a referenciam
  purrr::walk(
    .x = c(
      "ML_FEATURE_GENERATION", "ML_FEATURE_LINEAGE", "ML_FEATURE_STORE",
      "ML_MODEL_REGISTRY", "ML_MODEL_TARGET", "ML_MODEL_PREDICTION"
    ),
    .f = function(tabela){
      DBI::dbExecute(
        conn = DuckdbConnection(),
        statement = glue::glue("
          UPDATE im.{tabela} SET ID_ML_FEATURE_GENERATION = MAPA.DEFINITIVO
          FROM {mapaGeracao}
          WHERE im.{tabela}.ID_ML_FEATURE_GENERATION = MAPA.PROVISORIO
        ")
      )
    }
  )
  # Modelo nas tabelas que o referenciam
  purrr::walk(
    .x = c("ML_MODEL_REGISTRY", "ML_MODEL_TARGET", "ML_MODEL_ARTIFACT", "ML_MODEL_PREDICTION"),
    .f = function(tabela){
      DBI::dbExecute(
        conn = DuckdbConnection(),
        statement = DuckdbBindParams(glue::glue("UPDATE im.{tabela} SET ID_ML_MODEL_REGISTRY = ? WHERE ID_ML_MODEL_REGISTRY = 0"), list(idModelo))
      )
    }
  )
  # Grava a troca em im
  DBI::dbCommit(DuckdbConnection())
  transacaoConfirmada <- TRUE

  ## Retorno
  # Identificadores definitivos do modelo e das geracoes
  geracoesDefinitivas <- DBI::dbGetQuery(
    conn = DuckdbConnection(),
    statement = "SELECT DISTINCT ID_ML_FEATURE_GENERATION AS ID FROM im.ML_FEATURE_GENERATION"
  )$ID
  # Retorna os identificadores definitivos do modelo e das geracoes de features
  return(list(modelRegistry = idModelo, featureGeneration = as.integer(geracoesDefinitivas)))
}
####
## Fim
#
