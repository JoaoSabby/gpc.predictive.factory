#' @title Gerar a Linhagem de Features de Crédito Tomado
#'
#' @usage
#' GenerateFeatureLineage_IM_ML_TOMADOR_CREDITO(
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
#' Calcula, para cada cliente, as medianas mensais do crédito tomado no Sistema Financeiro
#' Nacional e no Banrisul na summary window, e a mediana da razão entre o crédito no
#' Banrisul e o crédito no SFN.
#'
#' @details
#' O crédito tomado é a soma de `VLR_VENCIDO` e `VLR_VINCENDO` por cliente e mês, obtido
#' de `OPERACAO_SFN_BMZ` (SFN) e de `OPERACAO_BANRI` (Banrisul) e gravado em tabelas
#' temporárias. As duas séries são unidas por `full_join()` por cliente e mês, e, para
#' cada mês:
#'
#' - \eqn{B = \mathrm{coalesce}(B^{ori}, 0)};
#' - \eqn{S = \mathrm{coalesce}(S^{ori}, B)};
#' - razão \eqn{R = 0} se \eqn{S = 0}; \eqn{R = 1} se \eqn{B \ge S}; caso contrário,
#'   \eqn{R = B / S} arredondada a seis casas.
#'
#' Por fim, cada coluna é resumida pela mediana aproximada por cliente.
#'
#' ::: {.callout-note}
#' <i class="fa-solid fa-circle-info"></i> **População:**
#' Apenas a série do SFN é restrita aos clientes válidos. Como a série do Banrisul não é
#' filtrada e a junção é completa, a tabela de saída também contém clientes fora da
#' população válida; eles são descartados na junção à esquerda da feature store.
#' :::
#'
#' A função segue o contrato comum das lineages: monta o nome da tabela de saída
#' `IM_ML_TOMADOR_CREDITO_{SUFIXO}`; quando `featureGenerationProcessed` é `TRUE`, retorna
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
#' `r flow_embed(flow_view(GenerateFeatureLineage_IM_ML_TOMADOR_CREDITO,
#'   prefix = "##", code = FALSE, narrow = TRUE),
#'   "GenerateFeatureLineage_IM_ML_TOMADOR_CREDITO_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(GenerateFeatureLineage_IM_ML_TOMADOR_CREDITO,
#'   max_depth = 2, show_imports = "packages", lines = FALSE),
#'   "GenerateFeatureLineage_IM_ML_TOMADOR_CREDITO_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto, em estágio homologado.
#'
#' @section Efeitos Colaterais:
#' - fecha as conexões de banco de dados ao final, inclusive em caso de erro, por meio de
#'   `on.exit(TerminateNodeRun())`;
#' - remove, se existir, e recria a tabela `IM_ML_TOMADOR_CREDITO_{SUFIXO}` no Oracle.
#' - cria e remove as tabelas temporárias `IM_TMP_ML_TOMADOR_CREDITO_TEMP1{SUFIXO}`,
#'   `IM_TMP_ML_TOMADOR_CREDITO_TEMP2{SUFIXO}` e
#'   `IM_TMP_ML_TOMADOR_CREDITO_TEMP3{SUFIXO}`, por meio de `DbDropMemoryTable()`; os
#'   nomes não têm underline antes do sufixo.
#' - grava o SQL das tabelas geradas em `ML_FEATURE_LINEAGE`, por meio de
#'   `Publish_ML_FEATURE_LINEAGE()`.
#'
#' @section Linhagem de Dados:
#' +---------------------+---------------------------------------------------------------+
#' | Elemento            | Valor                                                         |
#' +=====================+===============================================================+
#' | Tabelas de origem   | `OPERACAO_SFN_BMZ`, `OPERACAO_BANRI`, `tabelaClientesValidos` |
#' +---------------------+---------------------------------------------------------------+
#' | Filtro de período   | `DATA_REFERENCIA` entre `dataFeaturesSummary` e               |
#' |                     | `dataFeaturesSnapshot`                                        |
#' +---------------------+---------------------------------------------------------------+
#' | Chave de junção     | `SEQUENCIA_CLIENTE` e `DATA_REFERENCIA`                       |
#' +---------------------+---------------------------------------------------------------+
#' | Tabelas temporárias | `IM_TMP_ML_TOMADOR_CREDITO_TEMP1{SUFIXO}`,                    |
#' |                     | `..._TEMP2{SUFIXO}`, `..._TEMP3{SUFIXO}`                      |
#' +---------------------+---------------------------------------------------------------+
#' | Tabela de saída     | `IM_ML_TOMADOR_CREDITO_{SUFIXO}`                              |
#' +---------------------+---------------------------------------------------------------+
#'
#' @section Dicionário de Features:
#' +--------------------------------+---------------------------------------------------+
#' | Coluna                         | Descrição                                         |
#' +================================+===================================================+
#' | `SEQUENCIA_CLIENTE`            | Identificador do cliente                          |
#' +--------------------------------+---------------------------------------------------+
#' | `VelCreditoTomadoSFN_Ori`      | Mediana mensal do crédito tomado no SFN, sem      |
#' |                                | imputação; decimal (12, 2)                        |
#' +--------------------------------+---------------------------------------------------+
#' | `CreditoTomadoSFN`             | Mediana mensal do crédito no SFN, com imputação   |
#' |                                | pelo valor do Banrisul; decimal (12, 2)           |
#' +--------------------------------+---------------------------------------------------+
#' | `VekCreditoTomadoBanrisul_Ori` | Mediana mensal do crédito tomado no Banrisul, sem |
#' |                                | imputação; decimal (12, 2)                        |
#' +--------------------------------+---------------------------------------------------+
#' | `CreditoTomadoBanrisul`        | Mediana mensal do crédito no Banrisul, com zero   |
#' |                                | para meses ausentes; decimal (12, 2)              |
#' +--------------------------------+---------------------------------------------------+
#' | `RazaoCreditoTomado`           | Mediana mensal da razão Banrisul sobre SFN,       |
#' |                                | limitada a 1; decimal (7, 6)                      |
#' +--------------------------------+---------------------------------------------------+
#'
#' @param tabelaClientesValidos Vetor de caracteres de comprimento 1 com o nome da tabela
#'   de clientes válidos (`IM_ML_CLIENTES_VALIDOS_{SUFIXO}`), usada para restringir a
#'   população por `semi_join()`.
#' @param sufixoTabela Vetor de caracteres; o primeiro elemento, em maiúsculas, compõe o
#'   nome da tabela de saída, como `"TREINO"` ou `"PREDICAO"`. Valor padrão de referência:
#'   `""`, sobrescrito pelos pipelines.
#' @param dataFeatures Data de referência dos preditores, no formato `"AAAA-MM-DD"`.
#'   Compõe `bindVariables`, declarada no bloco PL/SQL do CTAS.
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
#'   (`IM_ML_TOMADOR_CREDITO_{SUFIXO}`).
#'
#' @family Feature Lineage
#'
#' @seealso \code{\link{BuildPipelineHistoricalData}},
#'   \code{\link{Generate_IM_ML_FEATURE_STORE}}, \code{\link{TerminateNodeRun}}
#'
#' @references
#' Banco Central do Brasil. Sistema de Informações de Crédito (SCR).
#' \url{https://www.bcb.gov.br/estabilidadefinanceira/scr}
#'
#' Oracle Database In-Memory Guide.
#' \url{https://docs.oracle.com/en/database/oracle/oracle-database/19/inmem/}
#'
#' dbplyr: A dplyr back end for databases.
#' \url{https://dbplyr.tidyverse.org/}
#'
#' @examples
#' \dontrun{
#' # Pré-condição: conexão Oracle e tabela de clientes válidos criadas
#' tabelaFeature <- GenerateFeatureLineage_IM_ML_TOMADOR_CREDITO(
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
GenerateFeatureLineage_IM_ML_TOMADOR_CREDITO <- function(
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
  
  ## Registro da finalizacao de seguranca
  # Define finalizacao da execucao
  on.exit(TerminateNodeRun())
  
  ## Definicao do nome da tabela
  # Sufixo em maiusculo
  sufixoTabela <- str_to_upper(sufixoTabela[1L])
  
  # Monta nome da tabela
  tabelaFeature <- str_c("IM_ML_TOMADOR_CREDITO_", str_to_upper(sufixoTabela))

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
  tabelaFeatureTemp1 <- str_c("IM_TMP_ML_TOMADOR_CREDITO_TEMP1", str_to_upper(sufixoTabela))
  tabelaFeatureTemp2 <- str_c("IM_TMP_ML_TOMADOR_CREDITO_TEMP2", str_to_upper(sufixoTabela))
  tabelaFeatureTemp3 <- str_c("IM_TMP_ML_TOMADOR_CREDITO_TEMP3", str_to_upper(sufixoTabela))
  
  ## Serie mensal de credito no SFN
  # Gerar preditores da tabela OPERACAO_SFN_BMZ
  # Guarda a auditoria de cada CTAS (steps), para registro da lineage
  lineageSteps <- list()
  lineageSteps[[length(lineageSteps) + 1L]] <- Db("OPERACAO_SFN_BMZ") |> 
    select(
      DATA_REFERENCIA,
      SEQUENCIA_CLIENTE, 
      VLR_VENCIDO,
      VLR_VINCENDO
    ) |> 
    filter(
      between(DATA_REFERENCIA, !!DbBindVariables("dataFeaturesSummary"), !!DbBindVariables("dataFeaturesSnapshot"))
    ) |> 
    semi_join(
      Db(tabelaClientesValidos),
      by = "SEQUENCIA_CLIENTE"
    ) |> 
    group_by(SEQUENCIA_CLIENTE, DATA_REFERENCIA) |> 
    summarise(
      VelCreditoTomadoSFN_Ori = sum((VLR_VENCIDO + VLR_VINCENDO), na.rm = TRUE)
    ) |> 
    ungroup() |> 
    DbCreateTableMemoryFromQuery(tabelaFeatureTemp1, bindVariables = bindVariables)
  
  ## Serie mensal de credito no Banrisul
  lineageSteps[[length(lineageSteps) + 1L]] <- Db("OPERACAO_BANRI") |> 
    select(
      DATA_REFERENCIA,
      SEQUENCIA_CLIENTE, 
      VLR_VENCIDO,
      VLR_VINCENDO
    ) |> 
    filter(
      between(DATA_REFERENCIA, !!DbBindVariables("dataFeaturesSummary"), !!DbBindVariables("dataFeaturesSnapshot"))
    ) |> 
    group_by(DATA_REFERENCIA, SEQUENCIA_CLIENTE) |> 
    summarise(
      VekCreditoTomadoBanrisul_Ori = sum((VLR_VENCIDO + VLR_VINCENDO), na.rm = TRUE)
    ) |> 
    ungroup() |> 
    DbCreateTableMemoryFromQuery(tabelaFeatureTemp2, bindVariables = bindVariables)
  
  ## Calculo da razao e mediana por cliente
  lineageSteps[[length(lineageSteps) + 1L]] <- Db(tabelaFeatureTemp1) |> 
    full_join(
      Db(tabelaFeatureTemp2),
      by = c("DATA_REFERENCIA", "SEQUENCIA_CLIENTE")
    ) |> 
    mutate(
      CreditoTomadoBanrisul = coalesce(VekCreditoTomadoBanrisul_Ori, 0),
      CreditoTomadoSFN = coalesce(VelCreditoTomadoSFN_Ori, CreditoTomadoBanrisul),
      RazaoCreditoTomado = case_when(
        (CreditoTomadoSFN == 0)                     ~ 0L,
        (CreditoTomadoBanrisul >= CreditoTomadoSFN) ~ 1L,
        TRUE                                        ~ round((CreditoTomadoBanrisul / CreditoTomadoSFN), digits = 6L)
      )
    ) |> 
    select(
      SEQUENCIA_CLIENTE, DATA_REFERENCIA, 
      VelCreditoTomadoSFN_Ori, CreditoTomadoSFN, 
      VekCreditoTomadoBanrisul_Ori, CreditoTomadoBanrisul, RazaoCreditoTomado
    ) |> 
    DbCreateTableMemoryFromQuery(tabelaFeatureTemp3, bindVariables = bindVariables)
    
  lineageSteps[[length(lineageSteps) + 1L]] <- Db(tabelaFeatureTemp3) |> 
    group_by(SEQUENCIA_CLIENTE) |> 
    summarise(
      VelCreditoTomadoSFN_Ori = APPROX_MEDIAN(VelCreditoTomadoSFN_Ori),
      CreditoTomadoSFN = APPROX_MEDIAN(CreditoTomadoSFN),
      VekCreditoTomadoBanrisul_Ori = APPROX_MEDIAN(VekCreditoTomadoBanrisul_Ori),
      CreditoTomadoBanrisul = APPROX_MEDIAN(CreditoTomadoBanrisul),
      RazaoCreditoTomado = APPROX_MEDIAN(RazaoCreditoTomado)
    ) |> 
    ungroup() |> 
    DbCast(
      SEQUENCIA_CLIENTE = DbCastTo_SEQUENCIA_CLIENTE(),
      VelCreditoTomadoSFN_Ori = DbCastToDouble(12L, 2L),
      CreditoTomadoSFN = DbCastToDouble(12L, 2L),
      VekCreditoTomadoBanrisul_Ori = DbCastToDouble(12L, 2L),
      CreditoTomadoBanrisul = DbCastToDouble(12L, 2L),
      RazaoCreditoTomado = DbCastToDouble(7L, 6L)
    ) |> 
    DbCreateTableMemoryFromQuery(tabelaFeature, bindVariables = bindVariables)
  
  DbDropMemoryTable(tabelaFeatureTemp1)
  DbDropMemoryTable(tabelaFeatureTemp2)
  DbDropMemoryTable(tabelaFeatureTemp3)
  
  ## Registro da lineage
  # Grava as etapas de auditoria em im.ML_FEATURE_LINEAGE
  Publish_ML_FEATURE_LINEAGE(
    lineageName = "IM_ML_TOMADOR_CREDITO",
    lineageSteps = lineageSteps,
    sufixoTabela = sufixoTabela,
    dataFeatures = dataFeatures,
    summaryWindow = summaryWindow,
    landmarkWindow = landmarkWindow
  )
  
  ## Retorno do nome da tabela
  # Retorna sucesso visivel
  return(invisible(tabelaFeature))
}
####
## Fim
#
