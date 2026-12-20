#' @title Disponibilizar os Resultados da Execução no Banco Nativo do DuckDB
#'
#' @usage
#' DeployDuckdb()
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Copia para o banco nativo do DuckDB (`dk`) as linhas das tabelas `ML_*` publicadas no
#' banco em memória (`im`) durante a execução, já com os identificadores definitivos.
#'
#' @details
#' É chamada por `RunPipeline()` depois de `AssignIdentifiers_ML_IM()` e antes de
#' `DeployOracle()`. As tabelas são copiadas na ordem das chaves estrangeiras, em uma
#' única transação de `dk`, apenas com as linhas cujo identificador ainda não está em `dk`:
#'
#' | Tabela | Identificador verificado |
#' |:---|:---|
#' | `ML_FEATURE_GENERATION`, `ML_FEATURE_LINEAGE`, `ML_FEATURE_STORE` | `ID_ML_FEATURE_GENERATION` |
#' | `ML_MODEL_REGISTRY`, `ML_MODEL_TARGET`, `ML_MODEL_ARTIFACT`, `ML_MODEL_PREDICTION` | `ID_ML_MODEL_REGISTRY` |
#'
#' A verificação torna a cópia idempotente: uma geração de features reaproveitada de
#' execução anterior não é duplicada, e a retomada após uma falha não repete linhas.
#'
#' Antes da cópia, a lineage e a feature store de cada geração recalculada, isto é, com
#' registro em `im.ML_FEATURE_GENERATION`, são removidas de `dk`. Uma geração só é recalculada quando o Oracle ainda não a tem
#' (`CheckFeatureGenerationExists()`); se uma execução anterior a gravou em `dk` e falhou
#' antes do Oracle, as features recalculadas substituem as de `dk`, e os dois destinos
#' ficam com o mesmo snapshot. Gerações apenas reaproveitadas não têm registro em
#' `im.ML_FEATURE_GENERATION`: a feature store copiada de `dk` para `im` pela
#' `Publish_ML_FEATURE_STORE()` não é regravada em `dk`. Em caso de erro, a transação é desfeita e as tabelas de `im` são
#' preservadas.
#'
#' O cliente Quack não aceita, numa mesma instrução, gravar em `dk` e ler de `dk` ou de
#' `im`, nem `DELETE` com subconsulta em outro catálogo. Por isso, antes da transação,
#' as linhas de cada tabela de `im` e as chaves que permanecem em `dk` são copiadas para
#' tabelas temporárias locais (`temp.DEPLOY_<TABELA>` e `temp.DEPLOY_KEYS_<TABELA>`). Na
#' transação, a remoção usa a lista de gerações como literais e a cópia é
#' `INSERT INTO dk.<TABELA> BY NAME SELECT ... FROM temp.DEPLOY_<TABELA> ANTI JOIN
#' temp.DEPLOY_KEYS_<TABELA>`. As tabelas temporárias são removidas ao final.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(DeployDuckdb, prefix = "##", code = FALSE,
#'   narrow = TRUE), "DeployDuckdb_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(DeployDuckdb, max_depth = 2,
#'   show_imports = "packages", lines = FALSE), "DeployDuckdb_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.2.0 do projeto, em estágio homologado; substitui,
#' com `AssignIdentifiers_ML_IM()`, a `ConsolidateTables_ML()`.
#'
#' @section Efeitos Colaterais:
#' - substitui a lineage e a feature store das gerações recalculadas e insere linhas nas
#'   tabelas `ML_*` de `dk`;
#' - cria e remove tabelas temporárias locais `temp.DEPLOY_*`.
#'
#' @returns Vetor inteiro nomeado, invisível, com o número de linhas inseridas por tabela.
#'
#' @family Fluxo de Dados
#'
#' @seealso \code{\link{AssignIdentifiers_ML_IM}}, \code{\link{DeployOracle}},
#'   \code{\link{DropTables_ML_IM}}, \code{\link{RunPipeline}}
#'
#' @references
#' DuckDB Foundation. INSERT Statement: INSERT INTO ... BY NAME.
#' \url{https://duckdb.org/docs/sql/statements/insert}
#'
#' DuckDB Foundation. Transaction Management.
#' \url{https://duckdb.org/docs/sql/statements/transactions}
#'
#' @examples
#' \dontrun{
#' DeployDuckdb()
#' }
#'
#' @importFrom DBI dbExecute dbGetQuery dbBegin dbCommit dbRollback
#' @importFrom glue glue
#' @importFrom purrr imap_int iwalk walk
#'
#' @export
DeployDuckdb <- function(){
  ## Tabelas e identificadores verificados
  # Ordem das chaves estrangeiras
  tabelas <- c(
    ML_FEATURE_GENERATION = "ID_ML_FEATURE_GENERATION",
    ML_FEATURE_LINEAGE = "ID_ML_FEATURE_GENERATION",
    ML_FEATURE_STORE = "ID_ML_FEATURE_GENERATION",
    ML_MODEL_REGISTRY = "ID_ML_MODEL_REGISTRY",
    ML_MODEL_TARGET = "ID_ML_MODEL_REGISTRY",
    ML_MODEL_ARTIFACT = "ID_ML_MODEL_REGISTRY",
    ML_MODEL_PREDICTION = "ID_ML_MODEL_REGISTRY"
  )
  # Tabelas cujas linhas das geracoes novas (com registro em im.ML_FEATURE_GENERATION)
  # substituem as de dk; a geracao reaproveitada ja esta em dk e nao e regravada
  tabelasSubstituidas <- c("ML_FEATURE_LINEAGE", "ML_FEATURE_STORE")
  # Conexao unica, usada tambem no rollback
  conexao <- DuckdbConnection()

  ## Copias locais
  # O cliente Quack nao grava em dk uma consulta que tambem le de dk ou de im; as linhas
  # de im e as chaves ja presentes em dk sao copiadas para tabelas temporarias locais
  purrr::iwalk(
    .x = tabelas,
    .f = function(chave, tabela){
      # Linhas da execucao em im
      DBI::dbExecute(
        conn = conexao,
        statement = glue::glue("CREATE OR REPLACE TEMPORARY TABLE DEPLOY_{tabela} AS SELECT * FROM im.{tabela}")
      )
      # Chaves de dk que permanecem apos a substituicao das geracoes novas
      # DEPLOY_ML_FEATURE_GENERATION ja existe: e a primeira tabela da lista
      filtro <- if(tabela %in% tabelasSubstituidas){
        glue::glue("WHERE {chave} NOT IN (SELECT {chave} FROM temp.DEPLOY_ML_FEATURE_GENERATION)")
      } else {
        ""
      }
      DBI::dbExecute(
        conn = conexao,
        statement = glue::glue("CREATE OR REPLACE TEMPORARY TABLE DEPLOY_KEYS_{tabela} AS SELECT DISTINCT {chave} FROM dk.{tabela} {filtro}")
      )
    }
  )
  # Remove as tabelas temporarias ao final, com ou sem erro
  on.exit(
    purrr::walk(
      .x = names(tabelas),
      .f = \(tabela){
        DBI::dbExecute(conn = conexao, statement = glue::glue("DROP TABLE IF EXISTS temp.DEPLOY_{tabela}"))
        DBI::dbExecute(conn = conexao, statement = glue::glue("DROP TABLE IF EXISTS temp.DEPLOY_KEYS_{tabela}"))
      }
    ),
    add = TRUE
  )
  ## Abertura da transacao em dk
  # Desfaz tudo em caso de erro; o rollback precede a remocao das tabelas temporarias
  DBI::dbBegin(conexao)
  transacaoConfirmada <- FALSE
  on.exit(if(!transacaoConfirmada) DBI::dbRollback(conexao), add = TRUE, after = FALSE)

  ## Substituicao das features regeneradas
  # Lineage e feature store das geracoes novas saem de dk; os identificadores vao como
  # literais, pois o cliente Quack nao executa DELETE com subconsulta em im
  geracoes <- DBI::dbGetQuery(
    conn = conexao,
    statement = "SELECT DISTINCT ID_ML_FEATURE_GENERATION AS ID FROM temp.DEPLOY_ML_FEATURE_GENERATION"
  )$ID
  purrr::walk(
    .x = tabelasSubstituidas,
    .f = function(tabela){
      # Sem geracao nova, nada e substituido
      if(length(geracoes) == 0L){
        return(invisible(0L))
      }
      DBI::dbExecute(
        conn = conexao,
        statement = glue::glue(
          "DELETE FROM dk.{tabela} WHERE ID_ML_FEATURE_GENERATION IN ({paste(as.integer(geracoes), collapse = ', ')})"
        )
      )
    }
  )

  ## Copia para dk
  # Somente as linhas cujo identificador ainda nao esta em dk
  linhas <- purrr::imap_int(
    .x = tabelas,
    .f = function(chave, tabela){
      as.integer(DBI::dbExecute(
        conn = conexao,
        statement = glue::glue("
          INSERT INTO dk.{tabela} BY NAME
          SELECT x.* FROM temp.DEPLOY_{tabela} x
          ANTI JOIN temp.DEPLOY_KEYS_{tabela} y USING ({chave})
        ")
      ))
    }
  )

  ## Confirmacao da transacao
  # Grava as alteracoes em dk
  DBI::dbCommit(conexao)
  transacaoConfirmada <- TRUE

  ## Retorno
  # Linhas inseridas por tabela
  return(invisible(linhas))
}
####
## Fim
#
