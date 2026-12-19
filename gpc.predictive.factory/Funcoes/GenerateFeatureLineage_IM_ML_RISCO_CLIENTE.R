#' @title Gerar a Linhagem de Features de Risco e Limites do Cliente
#'
#' @usage
#' GenerateFeatureLineage_IM_ML_RISCO_CLIENTE(
#'   tabelaClientesValidos,
#'   sufixoTabela,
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
#' Gera, para cada cliente válido, a classificação de risco, o score, o perfil, os
#' indicadores de funcionalismo público e de crédito na data de referência, e as medianas
#' mensais dos limites de crédito na summary window.
#'
#' @details
#' O processamento usa duas tabelas temporárias:
#'
#' #. `IM_TMP_ML_RISCO_CLIENTE_TEMP1_{SUFIXO}`: para cada cliente e mês da janela de
#'    agregação, mantém o registro de `RISCO_CLIENTE` com o maior `DATE_HORA_GERACAO` e,
#'    em caso de empate, a primeira linha; associa o indicador de funcionalismo público,
#'    verdadeiro quando a descrição do perfil em `TIPO_PERFIL_CLIENTE` contém `INDIRETA`,
#'    `PUB` ou `BANRISUL`;
#' #. `IM_TMP_ML_RISCO_CLIENTE_TEMP2_{SUFIXO}`: seleciona os atributos categóricos e o
#'    score do mês de `dataFeatures`.
#'
#' A tabela de saída une, por `inner_join()`, as medianas aproximadas dos limites na
#' janela com os atributos do mês de referência. Por isso, apenas clientes com registro no
#' mês de `dataFeatures` permanecem na tabela.
#'
#' ::: {.callout-warning}
#' <i class="fa-solid fa-triangle-exclamation"></i> **Precisão do Score:**
#' `VegTotScore` é convertido com `DbCastToDouble(2L, 2L)`, isto é, `NUMBER(2, 2)` no
#' Oracle, que aceita apenas valores absolutos menores que 1. Se `TOT_SCORE_CLI` tiver
#' valores iguais ou superiores a 1, o Oracle rejeita a conversão.
#' :::
#'
#' A função segue o contrato comum das lineages: monta o nome da tabela de saída
#' `IM_ML_RISCO_CLIENTE_{SUFIXO}`; quando `featureGenerationProcessed` é `TRUE`, retorna
#' esse nome sem executar, pois a geração do contexto já foi publicada; caso contrário,
#' executa cada etapa no Oracle por `dbplyr` e grava o resultado com
#' `DbCreateTableMemoryFromQuery()`, que devolve a auditoria do CTAS (`DbAudit()`). As
#' auditorias são acumuladas em `lineageSteps`, na ordem de execução, e gravadas por
#' `Publish_ML_FEATURE_LINEAGE()` em `LINEAGE_CONTENT`; a tabela final é o último item. A
#' função é descoberta pelos pipelines de dados pelo prefixo
#' `GenerateFeatureLineage_IM_ML_` e executada uma vez para treino e uma vez para
#' predição.
#'
#' As datas e janelas do contexto formam a tibble `bindVariables`, declarada como
#' variáveis do bloco PL/SQL de cada CTAS (`DbDeclareBindVariable()`). Na consulta, cada
#' data é referenciada por `DbBindVariables()`, de modo que o texto SQL renderizado pelo R
#' (e o seu `query_sha256`) é o mesmo em todos os meses; apenas os valores declarados
#' mudam.
#'
#' Clientes ausentes da tabela recebem valor nulo nas colunas deste grupo após a junção em
#' `Generate_IM_ML_FEATURE_STORE()`.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(GenerateFeatureLineage_IM_ML_RISCO_CLIENTE,
#'   prefix = "##", code = FALSE, narrow = TRUE),
#'   "GenerateFeatureLineage_IM_ML_RISCO_CLIENTE_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(GenerateFeatureLineage_IM_ML_RISCO_CLIENTE,
#'   max_depth = 2, show_imports = "packages", lines = FALSE),
#'   "GenerateFeatureLineage_IM_ML_RISCO_CLIENTE_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto, em estágio homologado.
#'
#' @section Efeitos Colaterais:
#' - fecha as conexões de banco de dados ao final, inclusive em caso de erro, por meio de
#'   `on.exit(TerminateNodeRun())`;
#' - remove, se existir, e recria a tabela `IM_ML_RISCO_CLIENTE_{SUFIXO}` no Oracle.
#' - cria e remove as tabelas temporárias `IM_TMP_ML_RISCO_CLIENTE_TEMP1_{SUFIXO}` e
#'   `IM_TMP_ML_RISCO_CLIENTE_TEMP2_{SUFIXO}`, por meio de `DbDropMemoryTable()`.
#' - grava o SQL das tabelas geradas em `ML_FEATURE_LINEAGE`, por meio de
#'   `Publish_ML_FEATURE_LINEAGE()`.
#'
#' @section Linhagem de Dados:
#' +-------------------+-----------------------------------------------------------------+
#' | Elemento          | Valor                                                           |
#' +===================+=================================================================+
#' | Tabelas de origem | `RISCO_CLIENTE`, `TIPO_PERFIL_CLIENTE`, `tabelaClientesValidos` |
#' +-------------------+-----------------------------------------------------------------+
#' | Filtro de período | `DATA_REFERENCIA` entre `dataFeaturesSummary` e                 |
#' |                   | `dataFeaturesSnapshot`; atributos categóricos em `dataFeatures` |
#' +-------------------+-----------------------------------------------------------------+
#' | Chave de junção   | `SEQUENCIA_CLIENTE`; `PERFIL_CLIENTE` com `COD_PERFIL_RISCO`    |
#' +-------------------+-----------------------------------------------------------------+
#' | Tabelas           | `IM_TMP_ML_RISCO_CLIENTE_TEMP1_{SUFIXO}`,                       |
#' | temporárias       | `IM_TMP_ML_RISCO_CLIENTE_TEMP2_{SUFIXO}`                        |
#' +-------------------+-----------------------------------------------------------------+
#' | Tabela de saída   | `IM_ML_RISCO_CLIENTE_{SUFIXO}`                                  |
#' +-------------------+-----------------------------------------------------------------+
#'
#' @section Dicionário de Features:
#' +-------------------------+-----------------------------------------------------------+
#' | Coluna                  | Descrição                                                 |
#' +=========================+===========================================================+
#' | `SEQUENCIA_CLIENTE`     | Identificador do cliente                                  |
#' +-------------------------+-----------------------------------------------------------+
#' | `VegLimiteCalculado`    | Mediana mensal de `LIMITE_CALCULADO`; decimal (12, 2)     |
#' +-------------------------+-----------------------------------------------------------+
#' | `VegLimiteFinal`        | Mediana mensal de `LIMITE_FINAL`; decimal (12, 2)         |
#' +-------------------------+-----------------------------------------------------------+
#' | `VegLimiteMaximo`       | Mediana mensal de `LIMITE_MAXIMO`; decimal (12, 2)        |
#' +-------------------------+-----------------------------------------------------------+
#' | `VegLimiteCartao`       | Mediana mensal de `LIMITE_CARTAO`; decimal (12, 2)        |
#' +-------------------------+-----------------------------------------------------------+
#' | `VegClassificacaoRisco` | Classificação de risco no mês de referência; texto de     |
#' |                         | dois caracteres                                           |
#' +-------------------------+-----------------------------------------------------------+
#' | `VegTotScore`           | Score total do cliente no mês de referência; decimal (2,  |
#' |                         | 2)                                                        |
#' +-------------------------+-----------------------------------------------------------+
#' | `VegPerfilCliente`      | Código do perfil do cliente; texto de quatro caracteres   |
#' +-------------------------+-----------------------------------------------------------+
#' | `VegFuncPublico`        | Lógico: perfil de funcionalismo público ou do Banrisul    |
#' +-------------------------+-----------------------------------------------------------+
#' | `VegTemCredito`         | Lógico: `IND_TEM_CREDITO == "S"`; nulo quando o indicador |
#' |                         | é nulo                                                    |
#' +-------------------------+-----------------------------------------------------------+
#'
#' @param tabelaClientesValidos Vetor de caracteres de comprimento 1 com o nome da tabela
#'   de clientes válidos (`IM_ML_CLIENTES_VALIDOS_{SUFIXO}`), usada para restringir a
#'   população por `semi_join()`.
#' @param sufixoTabela Vetor de caracteres; o primeiro elemento, em maiúsculas, compõe o
#'   nome da tabela de saída, como `"TREINO"` ou `"PREDICAO"`.
#' @param dataFeatures Data de referência dos preditores, no formato `"AAAA-MM-DD"`.
#' @param summaryWindow Inteiro com o número de meses da summary window. Compõe
#'   `bindVariables`, declarada no bloco PL/SQL do CTAS.
#' @param landmarkWindow Inteiro com o número de meses da landmark window. Compõe
#'   `bindVariables`, declarada no bloco PL/SQL do CTAS.
#' @param dataFeaturesSummary Data inicial da summary window, no formato
#'   `"AAAA-MM-DD"`.
#' @param dataFeaturesSnapshot Data final da summary window, no formato `"AAAA-MM-DD"`.
#' @param dataFeaturesLandmark Data inicial da landmark window, no formato
#'   `"AAAA-MM-DD"`. Compõe `bindVariables`, declarada no bloco PL/SQL do CTAS.
#'
#' @param featureGenerationProcessed Valor lógico de comprimento 1. Quando `TRUE`, a
#'   geração de features do contexto já está no Oracle Database; a função apenas
#'   devolve o nome da tabela, sem executar o SQL (padrão: `FALSE`).
#' @returns Vetor de caracteres de comprimento 1, invisível, com o nome da tabela criada
#'   (`IM_ML_RISCO_CLIENTE_{SUFIXO}`).
#'
#' @family Feature Lineage
#'
#' @seealso \code{\link{BuildPipelineHistoricalData}},
#'   \code{\link{Generate_IM_ML_FEATURE_STORE}}, \code{\link{TerminateNodeRun}}
#'
#' @references
#' Oracle Database In-Memory Guide.
#' \url{https://docs.oracle.com/en/database/oracle/oracle-database/19/inmem/}
#'
#' dbplyr: A dplyr back end for databases.
#' \url{https://dbplyr.tidyverse.org/}
#'
#' @examples
#' \dontrun{
#' # Pré-condição: conexão Oracle e tabela de clientes válidos criadas
#' tabelaFeature <- GenerateFeatureLineage_IM_ML_RISCO_CLIENTE(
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
#' @export
GenerateFeatureLineage_IM_ML_RISCO_CLIENTE <- function(
    tabelaClientesValidos,
    sufixoTabela,
    dataFeatures,
    summaryWindow,
    landmarkWindow,
    dataFeaturesSummary,
    dataFeaturesSnapshot,
    dataFeaturesLandmark,
    featureGenerationProcessed = FALSE
){
  
  ## Registro da finalizacao de seguranca
  # Define finalizacao da execucao
  on.exit(TerminateNodeRun())
  
  ## Definicao do nome da tabela
  # Sufixo em maiusculo
  sufixoTabela <- str_to_upper(sufixoTabela[1L])
  
  # Monta nome da tabela
  tabelaFeature <- str_c("IM_ML_RISCO_CLIENTE_", str_to_upper(sufixoTabela))

  ## Reaproveitamento da geracao de features do contexto
  # Quando o contexto ja foi publicado no Oracle, o SQL nao e executado; a
  # composicao da feature store carrega os dados do DuckDB nativo
  if(isTRUE(featureGenerationProcessed)){
    return(invisible(tabelaFeature))
  }

  ## Variaveis do bloco PL/SQL do CTAS
  # Os valores entram na query por DbBindVariables(), o que mantem o SQL
  # renderizado identico entre meses e permite comparar as lineages
  bindVariables <- tibble(
    dataFeatures = dataFeatures,
    summaryWindow = summaryWindow,
    landmarkWindow = landmarkWindow,
    dataFeaturesSummary = dataFeaturesSummary,
    dataFeaturesSnapshot = dataFeaturesSnapshot,
    dataFeaturesLandmark = dataFeaturesLandmark
  )
  # Nomes das tabelas temporarias das etapas intermediarias
  tabelaFeatureTemp1 <- str_c("IM_TMP_ML_RISCO_CLIENTE_TEMP1_", str_to_upper(sufixoTabela))
  tabelaFeatureTemp2 <- str_c("IM_TMP_ML_RISCO_CLIENTE_TEMP2_", str_to_upper(sufixoTabela))
  
  ## Selecao do registro mensal mais recente
  # Guarda a auditoria de cada CTAS (steps), para registro da lineage
  lineageSteps <- list()
  lineageSteps[[length(lineageSteps) + 1L]] <- Db("RISCO_CLIENTE") |> 
    select(
      DATA_REFERENCIA,
      SEQUENCIA_CLIENTE, 
      DATE_HORA_GERACAO,
      CLASSIFICACAO_RISCO, 
      TOT_SCORE_CLI, 
      LIMITE_CALCULADO, 
      LIMITE_FINAL, 
      LIMITE_MAXIMO,
      PERFIL_CLIENTE, 
      IND_TEM_CREDITO, 
      LIMITE_CARTAO
    ) |> 
    filter(
      between(
        DATA_REFERENCIA, 
        !!DbBindVariables("dataFeaturesSummary"), 
        !!DbBindVariables("dataFeaturesSnapshot")
      )
    ) |>
    semi_join(
      Db(tabelaClientesValidos),
      by = "SEQUENCIA_CLIENTE"
    ) |> 
    group_by(DATA_REFERENCIA, SEQUENCIA_CLIENTE) |> 
    filter(
      (DATE_HORA_GERACAO == max(DATE_HORA_GERACAO))
    ) |> 
    filter(
      (row_number(SEQUENCIA_CLIENTE) == 1L)
    ) |> 
    ungroup() |> 
    left_join(
      Db("TIPO_PERFIL_CLIENTE") |> 
        filter(
          ((DESCR_PERFIL_RICSO %like% "%INDIRETA%") | (DESCR_PERFIL_RICSO %like% "%PUB%") | (DESCR_PERFIL_RICSO %like% "%BANRISUL%"))
        ) |> 
        distinct(COD_PERFIL_RISCO) |> 
        mutate(
          VegFuncPublico = 1L
        ),
      by = c("PERFIL_CLIENTE" = "COD_PERFIL_RISCO")
    ) |> 
    transmute(
      DATA_REFERENCIA,
      SEQUENCIA_CLIENTE,
      VegFuncPublico = coalesce(VegFuncPublico, 0L),
      VegTemCredito = ifelse(
        test = (IND_TEM_CREDITO == "S"),
        yes = 1L,
        no = 0L
      ),
      VegClassificacaoRisco = CLASSIFICACAO_RISCO,
      VegTotScore = TOT_SCORE_CLI, 
      VegPerfilCliente = PERFIL_CLIENTE,
      VegLimiteCalculado = LIMITE_CALCULADO,
      VegLimiteFinal = LIMITE_FINAL, 
      VegLimiteMaximo = LIMITE_MAXIMO,
      VegLimiteCartao = LIMITE_CARTAO
    ) |> 
    DbCreateTableMemoryFromQuery(tabelaFeatureTemp1, bindVariables = bindVariables)
  
  lineageSteps[[length(lineageSteps) + 1L]] <- Db(tabelaFeatureTemp1) |> 
    filter(
      (DATA_REFERENCIA == !!DbBindVariables("dataFeatures"))
    ) |> 
    select(
      SEQUENCIA_CLIENTE, 
      VegClassificacaoRisco,
      VegTotScore,
      VegPerfilCliente,
      VegFuncPublico,
      VegTemCredito
    ) |> 
    DbCreateTableMemoryFromQuery(tabelaFeatureTemp2, bindVariables = bindVariables)
  
  ## Atributos do mes, medianas dos limites e gravacao
  # Sumarizacoes
  lineageSteps[[length(lineageSteps) + 1L]] <- Db(tabelaFeatureTemp1) |> 
    group_by(SEQUENCIA_CLIENTE) |> 
    summarise(
      VegLimiteCalculado = APPROX_MEDIAN(VegLimiteCalculado),
      VegLimiteFinal     = APPROX_MEDIAN(VegLimiteFinal),
      VegLimiteMaximo    = APPROX_MEDIAN(VegLimiteMaximo),
      VegLimiteCartao    = APPROX_MEDIAN(VegLimiteCartao)
    ) |> 
    ungroup() |> 
    inner_join(
      Db(tabelaFeatureTemp2),
      by = "SEQUENCIA_CLIENTE"
    ) |> 
    DbCast(
      SEQUENCIA_CLIENTE = DbCastTo_SEQUENCIA_CLIENTE(),
      VegLimiteCalculado = DbCastToDouble(12L, 2L),
      VegLimiteFinal = DbCastToDouble(12L, 2L), 
      VegLimiteMaximo = DbCastToDouble(12L, 2L),  
      VegLimiteCartao = DbCastToDouble(12L, 2L),  
      VegClassificacaoRisco = DbCastToCharacter(2L),  
      VegTotScore = DbCastToDouble(2L, 2L),  
      VegPerfilCliente = DbCastToCharacter(4L),
      VegFuncPublico = DbCastToLogical(),
      VegTemCredito = DbCastToLogical()
    ) |> 
    DbCreateTableMemoryFromQuery(tabelaFeature, bindVariables = bindVariables)
  
  ## Remocao das tabelas temporarias
  DbDropMemoryTable(tabelaFeatureTemp1)
  DbDropMemoryTable(tabelaFeatureTemp2)
  
  ## Registro da lineage
  # Grava as etapas de auditoria em im.ML_FEATURE_LINEAGE
  Publish_ML_FEATURE_LINEAGE(
    lineageName = "IM_ML_RISCO_CLIENTE",
    lineageSteps = lineageSteps,
    sufixoTabela = sufixoTabela,
    dataFeatures = dataFeatures,
    summaryWindow = summaryWindow,
    landmarkWindow = landmarkWindow
  )
  
  ## Retorno do nome da tabela
  # Retorna sucesso invisivel
  return(invisible(tabelaFeature))
}
####
## Fim
#
