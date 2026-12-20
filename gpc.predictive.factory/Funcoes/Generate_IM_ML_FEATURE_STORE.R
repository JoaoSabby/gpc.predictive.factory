#' @title Consolidar as Lineages na Feature Store In-Memory
#'
#' @usage
#' Generate_IM_ML_FEATURE_STORE(
#'   nomesTabelas = list(
#'     "IM_ML_BHL_MARGEM_CONTRIBUICAO_PREDICAO", "IM_ML_CARTAO_CREDITO_PREDICAO",
#'     "IM_ML_CARTEIRA_CLIENTE_META_PREDICAO", "IM_ML_CLIENTE_PREDICAO",
#'     "IM_ML_COMPOSICAO_DIVIDA_PREDICAO", "IM_ML_CREDITO_LIQUIDACAO_PREDICAO",
#'     "IM_ML_DEBITO_AUTOMATICO_PREDICAO", "IM_ML_FONTE_RENDA_PREDICAO",
#'     "IM_ML_HISTORICO_AGENCIA_PREDICAO", "IM_ML_HISTORICO_CLIENTE_PREDICAO",
#'     "IM_ML_LIMITE_CLI_MES_PREDICAO", "IM_ML_PERFIL_RISCO_PREDICAO",
#'     "IM_ML_PORTABILIDADE_CREDITO_PREDICAO", "IM_ML_PORTABILIDADE_SALARIO_PREDICAO",
#'     "IM_ML_POS_KPI_CLIENTE_PF_MES_PREDICAO", "IM_ML_RFM_PREDICAO",
#'     "IM_ML_RISCO_CLIENTE_PREDICAO", "IM_ML_SEGMENTO_GPC", "IM_ML_SHARE_WALLET",
#'     "IM_ML_SLD_CONTA_CORR_POUP_PREDICAO", "IM_ML_TOMADOR_CREDITO_PREDICAO",
#'     "IM_ML_TRANSACOES_PREDICAO", "IM_ML_USO_DIGITAL_PREDICAO"
#'   ),
#'   tabelaClientesValidos,
#'   sufixoTabela = "",
#'   dataFeatures,
#'   summaryWindow,
#'   landmarkWindow,
#'   dataFeaturesSummary,
#'   dataFeaturesSnapshot,
#'   dataFeaturesLandmark,
#'   featureGenerationProcessed = FALSE
#' )
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Une, por `SEQUENCIA_CLIENTE`, a tabela de clientes válidos e todas as tabelas de
#' lineages em uma única tabela in-memory `IM_ML_FEATURE_STORE_{SUFIXO}`, acrescida
#' das colunas de contexto da referência e das janelas.
#'
#' @details
#' A consolidação é executada no Oracle em uma única consulta:
#'
#' #. cria o join group `IM_JG_ML_FEATURE_STORE_{SUFIXO}` sobre `SEQUENCIA_CLIENTE` para
#'    as tabelas de `nomesTabelas`, por meio de `DbCreateJoinGroup()`, o que acelera as
#'    junções em tabelas in-memory;
#' #. parte da tabela de clientes válidos, sem hints: as junções ficam a cargo do
#'    otimizador, com o join group e o perfil da sessão OLAP;
#' #. aplica `left_join()` sucessivos com cada tabela de lineage, por meio de
#'    `purrr::reduce()`;
#' #. acrescenta `DATA_REFERENCIA_FEATURE`, `JANELA_AGREGACAO` e `JANELA_HISTORICO`, que
#'    entram como variáveis do bloco PL/SQL do CTAS, por `DbBindVariables()`, e converte
#'    os tipos com `DbCast()`;
#' #. grava o resultado com `DbCreateTableMemoryFromQuery()`, com quatro threads de
#'    inserção.
#'
#' Como as junções são `left_join()` a partir da população válida, o número de linhas da
#' feature store é igual ao número de clientes válidos, desde que cada lineage tenha
#' no máximo uma linha por cliente. Clientes sem registro em uma lineage recebem
#' nulos nas colunas daquele grupo.
#'
#' ::: {.callout-note}
#' <i class="fa-solid fa-circle-info"></i> **Valores Padrão de Referência:**
#' A lista padrão de `nomesTabelas` reflete um conjunto antigo de tabelas de predição e
#' contém nomes que não seguem o padrão `_PREDICAO` (por exemplo, `IM_ML_SEGMENTO_GPC`).
#' Nos pipelines, o argumento é sempre informado com os nomes retornados pelos nodes
#' `trainingLineageTable_*` ou `predictionLineageTable_*`.
#' :::
#'
#' Os argumentos `dataFeaturesSummary`, `dataFeaturesSnapshot`, `dataFeaturesLandmark` e
#' `dataFeaturesSnapshot` não são usados no corpo da função.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(Generate_IM_ML_FEATURE_STORE, prefix = "##", code = FALSE,
#'   narrow = TRUE), "Generate_IM_ML_FEATURE_STORE_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(Generate_IM_ML_FEATURE_STORE,
#'   max_depth = 2, show_imports = "packages", lines = FALSE),
#'   "Generate_IM_ML_FEATURE_STORE_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto, em estágio homologado.
#'
#' @section Efeitos Colaterais:
#' - cria o join group `IM_JG_ML_FEATURE_STORE_{SUFIXO}` no Oracle;
#' - remove, se existir, e recria a tabela `IM_ML_FEATURE_STORE_{SUFIXO}`.
#'
#' @section Linhagem de Dados:
#' +---------------------+---------------------------------------------------------------+
#' | Elemento            | Valor                                                         |
#' +=====================+===============================================================+
#' | Tabelas de origem   | `tabelaClientesValidos` e as tabelas `IM_ML_{GRUPO}_{SUFIXO}` |
#' |                     | de `nomesTabelas`                                             |
#' +---------------------+---------------------------------------------------------------+
#' | Filtro de período   | nenhum; o período já está aplicado em cada lineage            |
#' +---------------------+---------------------------------------------------------------+
#' | Chave de junção     | `SEQUENCIA_CLIENTE`                                           |
#' +---------------------+---------------------------------------------------------------+
#' | Tabelas temporárias | join group `IM_JG_ML_FEATURE_STORE_{SUFIXO}`                  |
#' +---------------------+---------------------------------------------------------------+
#' | Tabela de saída     | `IM_ML_FEATURE_STORE_{SUFIXO}`                                |
#' +---------------------+---------------------------------------------------------------+
#'
#' @section Dicionário de Features:
#' +---------------------------+----------------------------------------------------------+
#' | Coluna                    | Descrição                                                |
#' +===========================+==========================================================+
#' | `SEQUENCIA_CLIENTE`       | Identificador do cliente                                 |
#' +---------------------------+----------------------------------------------------------+
#' | `DATA_REFERENCIA_FEATURE` | Data de referência dos preditores (`dataFeatures`), tipo |
#' |                           | data                                                     |
#' +---------------------------+----------------------------------------------------------+
#' | `JANELA_AGREGACAO`        | Summary window em meses, inteiro de três dígitos         |
#' +---------------------------+----------------------------------------------------------+
#' | `JANELA_HISTORICO`        | Landmark window em meses, inteiro de três dígitos        |
#' +---------------------------+----------------------------------------------------------+
#' | demais colunas            | Preditores de cada lineage, conforme a função            |
#' |                           | `GenerateFeatureLineage_IM_ML_*` correspondente          |
#' +---------------------------+----------------------------------------------------------+
#'
#' @param nomesTabelas Lista de nomes de tabelas de lineages no Oracle. O valor
#'   padrão é uma lista de referência com 23 tabelas de predição.
#' @param tabelaClientesValidos Vetor de caracteres de comprimento 1 com o nome da tabela
#'   de clientes válidos, base das junções.
#' @param sufixoTabela Vetor de caracteres; o primeiro elemento, em maiúsculas, compõe os
#'   nomes do join group e da tabela de saída (padrão: `""`).
#' @param dataFeatures Data de referência dos preditores, gravada em
#'   `DATA_REFERENCIA_FEATURE`.
#' @param summaryWindow Inteiro gravado em `JANELA_AGREGACAO`.
#' @param landmarkWindow Inteiro gravado em `JANELA_HISTORICO`.
#' @param dataFeaturesSummary Data inicial da janela de agregação. Não utilizada no corpo
#'   da função.
#' @param dataFeaturesSnapshot Data final da janela de agregação. Não utilizada no corpo
#'   da função.
#' @param dataFeaturesLandmark Data inicial da janela histórica. Não utilizada no corpo da
#'   função.
#' @param featureGenerationProcessed Lógico devolvido por
#'   `CheckFeatureGenerationExists()`. Quando `TRUE`, a função retorna o nome da tabela
#'   sem executar, pois a feature store do contexto é lida do DuckDB nativo por
#'   `Publish_ML_FEATURE_STORE()` (padrão: `FALSE`).
#'
#' @returns Vetor de caracteres de comprimento 1, invisível, com o nome da tabela
#'   `IM_ML_FEATURE_STORE_{SUFIXO}`.
#'
#' @family Feature Store
#'
#' @seealso \code{\link{DefineValidCustomers}}, \code{\link{ConsolidateHistoricalData}},
#'   \code{\link{BuildPipelineHistoricalData}}, \code{\link[purrr]{reduce}}
#'
#' @references
#' Hermann, J., & Del Balso, M. (2017). Meet Michelangelo: Uber's Machine Learning
#' Platform. Uber Engineering Blog.
#' \url{https://www.uber.com/blog/michelangelo-machine-learning-platform/}
#'
#' Oracle Database In-Memory Guide: Join Groups.
#' \url{https://docs.oracle.com/en/database/oracle/oracle-database/19/inmem/}
#'
#' dbplyr: A dplyr back end for databases.
#' \url{https://dbplyr.tidyverse.org/}
#'
#' @examples
#' \dontrun{
#' # Pré-condição: tabelas de lineages criadas no Oracle
#' tabelaFeatureStore <- Generate_IM_ML_FEATURE_STORE(
#'   nomesTabelas = list("IM_ML_CLIENTE_TREINO", "IM_ML_RFM_TREINO"),
#'   tabelaClientesValidos = "IM_ML_CLIENTES_VALIDOS_TREINO",
#'   sufixoTabela = "TREINO",
#'   dataFeatures = "2025-10-01",
#'   summaryWindow = 6L,
#'   landmarkWindow = 36L,
#'   dataFeaturesSummary = "2025-05-01",
#'   dataFeaturesSnapshot = "2025-10-31",
#'   dataFeaturesLandmark = "2022-11-01"
#' )
#' }
#'
#' @importFrom glue glue
#' @importFrom purrr map reduce
#'
#' @export
Generate_IM_ML_FEATURE_STORE <- function(
    nomesTabelas = list(
      "IM_ML_BHL_MARGEM_CONTRIBUICAO_PREDICAO",
      "IM_ML_CARTAO_CREDITO_PREDICAO",
      "IM_ML_CARTEIRA_CLIENTE_META_PREDICAO",        
      "IM_ML_CLIENTE_PREDICAO",       
      "IM_ML_COMPOSICAO_DIVIDA_PREDICAO",
      "IM_ML_CREDITO_LIQUIDACAO_PREDICAO",
      "IM_ML_DEBITO_AUTOMATICO_PREDICAO",
      "IM_ML_FONTE_RENDA_PREDICAO",
      "IM_ML_HISTORICO_AGENCIA_PREDICAO",
      "IM_ML_HISTORICO_CLIENTE_PREDICAO",
      "IM_ML_LIMITE_CLI_MES_PREDICAO",
      "IM_ML_PERFIL_RISCO_PREDICAO",
      "IM_ML_PORTABILIDADE_CREDITO_PREDICAO",
      "IM_ML_PORTABILIDADE_SALARIO_PREDICAO",
      "IM_ML_POS_KPI_CLIENTE_PF_MES_PREDICAO",
      "IM_ML_RFM_PREDICAO",
      "IM_ML_RISCO_CLIENTE_PREDICAO",
      "IM_ML_SEGMENTO_GPC",
      "IM_ML_SHARE_WALLET",
      "IM_ML_SLD_CONTA_CORR_POUP_PREDICAO",
      "IM_ML_TOMADOR_CREDITO_PREDICAO",
      "IM_ML_TRANSACOES_PREDICAO",
      "IM_ML_USO_DIGITAL_PREDICAO"
    ),
    tabelaClientesValidos,
    sufixoTabela = "",
    dataFeatures,
    summaryWindow,
    landmarkWindow,
    dataFeaturesSummary,
    dataFeaturesSnapshot,
    dataFeaturesLandmark,
    featureGenerationProcessed = FALSE
){
  
  ## Normalizacao do sufixo da tabela
  # Sufixo em maiusculo
  sufixoTabela <- str_to_upper(sufixoTabela[1L])
  # Nome da tabela de saida
  tabelaFeature <- str_c("IM_ML_FEATURE_STORE_", sufixoTabela)
  
  ## Contexto ja publicado
  # Retorna o nome da tabela sem executar; a feature store e lida do DuckDB
  if(isTRUE(featureGenerationProcessed)){
    return(invisible(tabelaFeature))
  }
  
  ## Criacao do join group
  # Cria join group para acelerar processamento de joins
  DbCreateJoinGroup(
    tableName = glue::glue("IM_JG_ML_FEATURE_STORE_{sufixoTabela}"),
    keyJoin = "SEQUENCIA_CLIENTE",
    tablesJoin = unlist(nomesTabelas)
  )
  
  ## Montagem das referencias das tabelas
  # Transforma os textos puros nos ponteiros virtuais de banco de dados
  listaPonteirosDbplyr <- map(nomesTabelas, Db, exibirTabela = FALSE)
  
  ## Variaveis do bloco PL/SQL do CTAS
  # Os valores entram na query por DbBindVariables(), o que mantem o SQL
  # renderizado identico entre meses
  bindVariables <- tibble(
    dataFeatures = dataFeatures,
    summaryWindow = summaryWindow,
    landmarkWindow = landmarkWindow
  )

  ## Consolidacao e gravacao da feature store
  # Processa left_joins
  reduce(
    .x = listaPonteirosDbplyr,
    .f = ~ left_join(
      x = .x, 
      y = .y, 
      by = "SEQUENCIA_CLIENTE"
    ),
    .init = Db(
      tabela = tabelaClientesValidos, 
      exibirTabela = FALSE
    )
  ) |> 
    mutate(
      DATA_REFERENCIA_FEATURE = !!DbBindVariables("dataFeatures"),
      JANELA_AGREGACAO = !!DbBindVariables("summaryWindow"),
      JANELA_HISTORICO = !!DbBindVariables("landmarkWindow")
    ) |> 
    select(
      SEQUENCIA_CLIENTE, 
      DATA_REFERENCIA_FEATURE, 
      JANELA_AGREGACAO, JANELA_HISTORICO, 
      everything()
    ) |> 
    DbCast(
      SEQUENCIA_CLIENTE = DbCastTo_SEQUENCIA_CLIENTE(),
      DATA_REFERENCIA_FEATURE = DbCastToDate(),
      JANELA_AGREGACAO = DbCastToInteger(3L),
      JANELA_HISTORICO = DbCastToInteger(3L)
    ) |> 
    DbCreateTableMemoryFromQuery(
      nomeTabela = tabelaFeature,
      bindVariables = bindVariables,
      nThreadsInsert = 4L
    )
  
  

  ## Retorno do nome da tabela
  # Retorna sucesso
  return(invisible(tabelaFeature))
}
####
## Fim
#
