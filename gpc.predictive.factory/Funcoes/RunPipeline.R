#' @title Executar o Pipeline Preditivo de um Modelo Preditivo
#'
#' @usage
#' RunPipeline(
#'   targetModel,
#'   dataReferencia = DbDataMax(),
#'   predictionHorizon = 3L,
#'   summaryWindow = 6L,
#'   landmarkWindow = 36L
#' )
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Ponto de entrada da Predictive Factory. Valida o nome do modelo preditivo, verifica se
#' o modelo preditivo já foi registrado para a combinação de parâmetros informada e,
#' quando ainda não existe, gera a configuração de execução, dispara o pipeline `targets`
#' e, ao final, disponibiliza os resultados no DuckDB nativo e no Oracle Database.
#'
#' @details
#' A identificação de uma execução é a combinação de `targetModel`, `dataReferencia`,
#' `predictionHorizon`, `summaryWindow` e `landmarkWindow`. A função segue as etapas:
#'
#' 1. converte `targetModel` para maiúsculas e valida o formato pela expressão regular
#'     `^[a-zA-Z0-9]+(_[a-zA-Z0-9]+)*$`: apenas letras, números e underline, sem underline
#'     no início, no fim ou repetido;
#' 1. leva `dataReferencia` ao primeiro dia do mês (`lubridate::floor_date()`), para que
#'     a verificação, a configuração e a publicação usem a mesma chave;
#' 1. garante a execução exclusiva (`CreatePipelineLock()`): se o arquivo
#'     `predictive_factory.lock` existe na pasta `gpc.predictive.factory`, outra
#'     execução está em andamento e a função é interrompida; caso contrário, cria o
#'     arquivo com o modelo, o PID e o início, e o remove ao final, com sucesso ou com
#'     erro;
#' 1. consulta `ML_MODEL_REGISTRY` no Oracle (`CheckPredictiveModelExists()`) e no DuckDB
#'     nativo (`dk`); se o modelo existir em um deles, completa o deploy pendente e
#'     encerra sem reprocessar;
#' 1. cria pastas, datas e o arquivo YAML de configuração por meio de
#'     `ConfigurePredictiveModelRun()`;
#' 1. garante, por `CheckExecutionContext_IM()`, que o catálogo `im` pertence a este
#'     modelo: se pertence (retomada), preserva as publicações dos nodes já concluídos;
#'     caso contrário, limpa `im` e invalida o store, para que todos os nodes sejam
#'     refeitos;
#' 1. carrega as opções `predy_*` de `Sources/options.yaml` em `im.ML_LIBRARY_OPTION`
#'     (`SetOptions()`), lidas pelos workers por `GetOption()`;
#' 1. executa `targets::tar_make()` com o script `_targets.R` do orquestrador, o
#'     repositório do modelo como `store`, relatório `"balanced"` e workers `crew`; os
#'     nodes publicam seus resultados no DuckDB em memória (`im`);
#' 1. publica os artefatos de log da execução (`Publish_ML_MODEL_ARTIFACT_LOG()`);
#' 1. troca, em `im`, os identificadores provisórios pelos definitivos das sequences de
#'     `dk` (`AssignIdentifiers_ML_IM()`);
#' 1. copia `im` para o banco nativo do DuckDB (`DeployDuckdb()`) e para o Oracle
#'     Database, por `ora_bulk` (`DeployOracle()`); em seguida, completa no Oracle, a
#'     partir de `dk`, as linhas das gerações de features do modelo que não vieram de
#'     `im` (gerações reaproveitadas);
#' 1. remove as tabelas de `im` (`DropTables_ML_IM()`).
#'
#' As etapas posteriores ao `tar_make()` ficam fora do grafo do `targets` porque
#' dependem do store completo (metadados, progresso e telemetria de todos os nodes) e
#' porque a atribuição dos identificadores e os deploys devem ocorrer uma única vez,
#' após o sucesso de todos os nodes.
#'
#' ::: {.callout-tip}
#' **Falha no deploy:** o Oracle não executa as cópias em uma única transação; uma falha
#' depois da cópia de `ML_MODEL_REGISTRY` deixaria o modelo registrado sem todos os
#' resultados. Por isso, quando o modelo é encontrado no Oracle ou em `dk`,
#' `RunPipeline()` verifica se `im` ainda guarda esta execução (mesmo target, data de
#' referência, horizonte e janelas) com identificadores definitivos e, nesse caso, chama
#' `DeployDuckdb()` e `DeployOracle()`, que copiam apenas o que falta, e
#' `DropTables_ML_IM()`. Se `im` já não guarda a execução (banco
#' em memória reiniciado ou ocupado por outra execução), localiza o modelo em `dk`, que
#' recebeu todos os resultados, e chama `DeployOracle(origem = "dk")`. Com o deploy
#' completo, nenhuma linha é copiada.
#'
#' A verificação em `dk` cobre a falha entre `DeployDuckdb()` e a cópia de
#' `ML_MODEL_REGISTRY` no Oracle: sem ela, uma nova chamada com `im` reiniciado refaria o
#' pipeline e registraria o mesmo contexto duas vezes em `dk`.
#' :::
#'
#' ::: {.callout-note}
#' <i class="fa-solid fa-database"></i> **Idempotência:**
#' Uma segunda chamada com os mesmos parâmetros não reprocessa o modelo: a existência do
#' registro em `ML_MODEL_REGISTRY` interrompe a execução antes da geração de dados.
#' :::
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(RunPipeline, prefix = "##", code = FALSE,
#'   narrow = TRUE), "RunPipeline_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(RunPipeline, max_depth = 2,
#'   show_imports = "packages", lines = FALSE), "RunPipeline_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto e revista na versão 0.2.0 (etapas de
#' identificadores e deploy após o `tar_make()`), em estágio homologado.
#'
#' @section Efeitos Colaterais:
#' - registra `on.exit(TerminateNodeRun())`, que fecha todas as conexões de banco de dados
#'   ao final, inclusive em caso de erro;
#' - cria a estrutura de pastas e o arquivo `_PredictiveModelRunConfig.yaml` do modelo,
#'   por meio de `ConfigurePredictiveModelRun()`;
#' - define a variável de ambiente `GPC_PREDICTIVE_FACTORY_RUN_CONFIG` e o lock de
#'   execução do modelo;
#' - cria e, ao final, remove o arquivo `predictive_factory.lock` na pasta
#'   `gpc.predictive.factory`, que impede duas learning tasks ao mesmo tempo;
#' - executa o pipeline `targets`, que grava o repositório `_targets` e as tabelas `ML_*`
#'   de `im`;
#' - insere as tabelas `ML_*` em `dk` e no Oracle Database e remove as tabelas de `im`.
#'
#' @param targetModel Vetor de caracteres de comprimento 1 com o nome do alvo de predição
#'   (por exemplo, `"OF_INFLOW_AUTHORISED"`). É convertido para maiúsculas; a execução é
#'   interrompida com erro quando contém caracteres fora de letras, números e underline.
#' @param dataReferencia Data de referência da execução (`Date` ou texto no formato
#'   `"AAAA-MM-DD"`). O padrão `DbDataMax()` usa a data mais recente disponível no banco.
#'   É levada ao primeiro dia do mês.
#' @param predictionHorizon Inteiro com o número de meses à frente a serem previstos
#'   (padrão: `3L`).
#' @param summaryWindow Inteiro com o número de meses usados na sumarização dos
#'   preditores (padrão: `6L`).
#' @param landmarkWindow Inteiro com o número de meses de profundidade histórica dos
#'   preditores (padrão: `36L`).
#'
#' @returns Retorna invisivelmente `TRUE` quando o modelo já existia e, após a execução,
#'   o identificador definitivo do modelo (`ID_ML_MODEL_REGISTRY`). Erros do pipeline são
#'   propagados por `tar_make()`.
#'
#' @family Orquestração do Pipeline
#'
#' @seealso \code{\link{CheckPredictiveModelExists}},
#'   \code{\link{ConfigurePredictiveModelRun}}, \code{\link{TerminateNodeRun}},
#'   \code{\link{AssignIdentifiers_ML_IM}}, \code{\link{DeployDuckdb}},
#'   \code{\link{DeployOracle}}, \code{\link{CreatePipelineLock}},
#'   \code{\link{SetOptions}},
#'   \code{\link[targets]{tar_make}}
#'
#' @references
#' Landau, W. M. (2021). The targets R package: a dynamic Make-like function-oriented
#' pipeline toolkit for reproducibility and high-performance computing. Journal of Open
#' Source Software, 6(57), 2959.
#' \url{https://doi.org/10.21105/joss.02959}
#'
#' The targets R Package User Manual.
#' \url{https://books.ropensci.org/targets/}
#'
#' crew: A Distributed Worker Launcher Framework.
#' \url{https://wlandau.github.io/crew/}
#'
#' @examples
#' \dontrun{
#' # Pré-condição: ambiente carregado por _Setup.R
#' RunPipeline(
#'   targetModel = "OF_INFLOW_AUTHORISED",
#'   dataReferencia = as.Date("2026-01-01"),
#'   predictionHorizon = 3L,
#'   summaryWindow = 6L,
#'   landmarkWindow = 36L
#' )
#' }
#'
#' @importFrom cli cli_alert_info
#' @importFrom DBI dbGetQuery
#' @importFrom lubridate floor_date
#' @importFrom targets tar_make
#'
#' @export
RunPipeline <- function(
    targetModel,
    dataReferencia = DbDataMax(),
    predictionHorizon = 3L,
    summaryWindow = 6L,
    landmarkWindow = 36L
){
  
  ## Registro da finalizacao de seguranca
  # Finalizacao de seguranca
  on.exit(TerminateNodeRun())
  
  ## Validacao do nome do modelo preditivo
  # Deixa em maiusculo
  targetModel <- toupper(targetModel)
  
  if(!grepl("^[a-zA-Z0-9]+(_[a-zA-Z0-9]+)*$", targetModel)){
    stop("targetModel permite somente letras maiúsculas de A a Z, números e underline.")
  }

  ## Data de referencia no primeiro dia do mes
  # Mesma chave na verificacao, na configuracao e na publicacao
  dataReferencia <- lubridate::floor_date(as.Date(dataReferencia), unit = "month")

  ## Execucao exclusiva da Predictive Factory
  # Cria o lock ou interrompe se outra execucao estiver ativa
  arquivoLock <- CreatePipelineLock(
    descricao = c(paste("targetModel:", targetModel), paste("dataReferencia:", as.character(dataReferencia)))
  )
  # Libera o lock ao final, com sucesso ou com erro
  on.exit(unlink(arquivoLock), add = TRUE)
  
  ## Verificacao de modelo ja registrado
  # Verifica se o modelo preditivo esta disponivel
  existsPredictiveModel <- CheckPredictiveModelExists(
    targetModel = targetModel,
    dataReferencia = dataReferencia,
    predictionHorizon = predictionHorizon,
    summaryWindow = summaryWindow,
    landmarkWindow = landmarkWindow
  )
  
  ## Verificacao do modelo no DuckDB nativo
  # Um deploy interrompido antes do Oracle deixa o modelo somente em dk
  idRegistro <- DBI::dbGetQuery(
    conn = DuckdbConnection(),
    statement = DuckdbBindParams("
      SELECT r.ID_ML_MODEL_REGISTRY
      FROM dk.ML_MODEL_REGISTRY r
      JOIN dk.ML_FEATURE_GENERATION g USING (ID_ML_FEATURE_GENERATION)
      WHERE r.TARGET_MODEL = ? AND r.DATA_REFERENCIA = ? AND r.PREDICTION_HORIZON = ?
        AND g.SUMMARY_WINDOW = ? AND g.LANDMARK_WINDOW = ?
    ", list(
      targetModel, dataReferencia, as.integer(predictionHorizon),
      as.integer(summaryWindow), as.integer(landmarkWindow)
    ))
  )$ID_ML_MODEL_REGISTRY
  # Informa quando o modelo esta registrado em dk, mas ainda nao no Oracle (deploy pendente)
  if(!existsPredictiveModel && length(idRegistro) > 0L){
    cli::cli_alert_info("Modelo {.val {idRegistro[1L]}} registrado no DuckDB nativo; completa a disponibilizacao no Oracle")
  }

  # Se o modelo existe no Oracle ou no DuckDB nativo
  if(existsPredictiveModel || length(idRegistro) > 0L){
    # Completa um deploy interrompido a partir de im, quando im guarda esta execucao
    execucaoEmIm <- try(
      expr = DBI::dbGetQuery(
        conn = DuckdbConnection(),
        statement = DuckdbBindParams("
          SELECT COUNT(*) AS N
          FROM im.ML_MODEL_REGISTRY r
          JOIN im.ML_FEATURE_GENERATION g USING (ID_ML_FEATURE_GENERATION)
          WHERE r.ID_ML_MODEL_REGISTRY > 0
            AND r.TARGET_MODEL = ? AND r.DATA_REFERENCIA = ? AND r.PREDICTION_HORIZON = ?
            AND g.SUMMARY_WINDOW = ? AND g.LANDMARK_WINDOW = ?
        ", list(
          targetModel, dataReferencia, as.integer(predictionHorizon),
          as.integer(summaryWindow), as.integer(landmarkWindow)
        ))
      )$N > 0,
      silent = TRUE
    )
    if(isTRUE(execucaoEmIm)){
      ids <- AssignIdentifiers_ML_IM()
      DeployDuckdb()
      DeployOracle()
      DeployOracle(origem = "dk", modelRegistry = ids$modelRegistry)
      DropTables_ML_IM()
      return(invisible(TRUE))
    }
    # Sem a execucao em im, completa o deploy a partir de dk, que ja recebeu os resultados
    if(length(idRegistro) == 1L){
      DeployOracle(origem = "dk", modelRegistry = idRegistro)
    }
    return(invisible(TRUE))
  }
  
  ## Geracao da configuracao de execucao
  # Definicao da configuracao de execucao
  modelRunConfig <- ConfigurePredictiveModelRun(
    targetModel = targetModel,
    dataReferencia = dataReferencia,
    predictionHorizon = predictionHorizon,
    summaryWindow = summaryWindow,
    landmarkWindow = landmarkWindow
  )
  
  ## Contexto da execucao no DuckDB em memoria
  # Limpa im e invalida o store quando im nao pertence a este modelo
  CheckExecutionContext_IM(
    idModel = modelRunConfig$idModel,
    storePath = modelRunConfig$paths$modelPath
  )

  ## Opcoes da execucao
  # Carrega Sources/options.yaml em im.ML_LIBRARY_OPTION, lida pelos workers
  SetOptions()

  ## Execucao do pipeline targets
  # Executa pipeline
  tar_make(
    script = modelRunConfig$paths$scriptPath,
    store = modelRunConfig$paths$modelPath,
    reporter = "balanced",
    use_crew = TRUE
  )

  ## Publicacao apos o pipeline
  # Identificadores ja atribuidos indicam retomada de um deploy interrompido
  identificadoresAtribuidos <- DBI::dbGetQuery(
    conn = DuckdbConnection(),
    statement = "SELECT COUNT(*) AS N FROM im.ML_MODEL_REGISTRY WHERE ID_ML_MODEL_REGISTRY > 0"
  )$N > 0
  # Artefatos de log da execucao, publicados uma unica vez
  if(!identificadoresAtribuidos){
    Publish_ML_MODEL_ARTIFACT_LOG(modelRunConfig = modelRunConfig)
  }
  # Identificadores definitivos em im
  idsDefinitivos <- AssignIdentifiers_ML_IM()
  # Disponibilizacao no banco nativo do DuckDB
  DeployDuckdb()
  # Disponibilizacao no Oracle, a partir de im
  DeployOracle()
  # Complemento a partir de dk: linhas de geracoes reaproveitadas ausentes no Oracle
  DeployOracle(origem = "dk", modelRegistry = idsDefinitivos$modelRegistry)
  # Remocao das tabelas da execucao em memoria
  DropTables_ML_IM()

  ## Retorno
  # Retorna o identificador definitivo do modelo
  return(invisible(idsDefinitivos$modelRegistry))
}
####
## Fim
#
