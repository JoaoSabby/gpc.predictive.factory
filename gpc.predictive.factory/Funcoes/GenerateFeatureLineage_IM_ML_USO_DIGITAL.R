#' @title Gerar a Linhagem de Features de Uso de Canais Digitais
#'
#' @usage
#' GenerateFeatureLineage_IM_ML_USO_DIGITAL(
#'   tabelaClientesValidos,
#'   sufixoTabela = "TREINO",
#'   dataFeatures = dataModelFeatures,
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
#' Calcula, para cada cliente válido, a mediana mensal da quantidade de transações
#' financeiras e de consultas realizadas no canal digital na summary window.
#'
#' @details
#' São consideradas as transações de `TRANSACOES` com `COD_SITUACAO_TRANSACAO == "OK"` e
#' `COD_CANAL == 2`. Uma transação é financeira quando `VALOR > 0` e consulta caso
#' contrário. As quantidades são somadas por cliente, mês e tipo, resumidas pela mediana
#' aproximada e pivotadas em colunas, com zero para o tipo ausente:
#' \deqn{\tilde{Q}_{c,t} = \mathrm{mediana}_{m} \sum_{i \in (c, m, t)} q_i}
#'
#' A função segue o contrato comum das lineages: monta o nome da tabela de saída
#' `IM_ML_USO_DIGITAL_{SUFIXO}`; quando `featureGenerationProcessed` é `TRUE`, retorna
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
#' `r flow_embed(flow_view(GenerateFeatureLineage_IM_ML_USO_DIGITAL,
#'   prefix = "##", code = FALSE, narrow = TRUE),
#'   "GenerateFeatureLineage_IM_ML_USO_DIGITAL_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(GenerateFeatureLineage_IM_ML_USO_DIGITAL,
#'   max_depth = 2, show_imports = "packages", lines = FALSE),
#'   "GenerateFeatureLineage_IM_ML_USO_DIGITAL_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto, em estágio homologado.
#'
#' @section Efeitos Colaterais:
#' - fecha as conexões de banco de dados ao final, inclusive em caso de erro, por meio de
#'   `on.exit(TerminateNodeRun())`;
#' - remove, se existir, e recria a tabela `IM_ML_USO_DIGITAL_{SUFIXO}` no Oracle.
#' - grava o SQL das tabelas geradas em `ML_FEATURE_LINEAGE`, por meio de
#'   `Publish_ML_FEATURE_LINEAGE()`.
#'
#' @section Linhagem de Dados:
#' +---------------------+-------------------------------------------------+
#' | Elemento            | Valor                                           |
#' +=====================+=================================================+
#' | Tabelas de origem   | `TRANSACOES`, `tabelaClientesValidos`           |
#' +---------------------+-------------------------------------------------+
#' | Filtro de período   | `DATA_REFERENCIA` entre `dataFeaturesSummary` e |
#' |                     | `dataFeaturesSnapshot`                          |
#' +---------------------+-------------------------------------------------+
#' | Chave de junção     | `SEQUENCIA_CLIENTE`                             |
#' +---------------------+-------------------------------------------------+
#' | Tabelas temporárias | nenhuma                                         |
#' +---------------------+-------------------------------------------------+
#' | Tabela de saída     | `IM_ML_USO_DIGITAL_{SUFIXO}`                    |
#' +---------------------+-------------------------------------------------+
#'
#' @section Dicionário de Features:
#' +---------------------------+---------------------------------------------------------+
#' | Coluna                    | Descrição                                               |
#' +===========================+=========================================================+
#' | `SEQUENCIA_CLIENTE`       | Identificador do cliente, sem conversão de tipo         |
#' +---------------------------+---------------------------------------------------------+
#' | `VfpQtdDigitalFinanceiro` | Mediana mensal da quantidade de transações financeiras; |
#' |                           | inteiro de quatro dígitos                               |
#' +---------------------------+---------------------------------------------------------+
#' | `VfpQtdDigitalConsulta`   | Mediana mensal da quantidade de consultas; inteiro de   |
#' |                           | quatro dígitos                                          |
#' +---------------------------+---------------------------------------------------------+
#'
#' @param tabelaClientesValidos Vetor de caracteres de comprimento 1 com o nome da tabela
#'   de clientes válidos (`IM_ML_CLIENTES_VALIDOS_{SUFIXO}`), usada para restringir a
#'   população por `semi_join()`.
#' @param sufixoTabela Vetor de caracteres; o primeiro elemento, em maiúsculas, compõe o
#'   nome da tabela de saída, como `"TREINO"` ou `"PREDICAO"`. Valor padrão de referência:
#'   `"TREINO"`, sobrescrito pelos pipelines.
#' @param dataFeatures Data de referência dos preditores, no formato `"AAAA-MM-DD"`.
#'   Compõe `bindVariables`, declarada no bloco PL/SQL do CTAS. Valor padrão de
#'   referência: `dataModelFeatures`, sobrescrito pelos pipelines.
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
#'   (`IM_ML_USO_DIGITAL_{SUFIXO}`).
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
#' tabelaFeature <- GenerateFeatureLineage_IM_ML_USO_DIGITAL(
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
GenerateFeatureLineage_IM_ML_USO_DIGITAL <- function(
    tabelaClientesValidos,
    sufixoTabela = "TREINO",
    dataFeatures = dataModelFeatures,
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
  sufixoTabela <- str_to_upper(sufixoTabela[1])
  
  # Monta nome da tabela
  tabelaFeature <- str_c("IM_ML_USO_DIGITAL_", str_to_upper(sufixoTabela))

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
  
  ## Agregacao, pivotamento e gravacao
  # Gera preditores da tabela TRANSACOES sobre uso digital
  # Guarda a auditoria de cada CTAS (steps), para registro da lineage
  lineageSteps <- list()
  lineageSteps[[length(lineageSteps) + 1L]] <- Db("TRANSACOES") |> 
    filter(
      (COD_SITUACAO_TRANSACAO == "OK"),
      (COD_CANAL == 2L),
      between(DATA_REFERENCIA, !!DbBindVariables("dataFeaturesSummary"), !!DbBindVariables("dataFeaturesSnapshot"))
    ) |> 
    semi_join(
      Db(tabelaClientesValidos),
      by = "SEQUENCIA_CLIENTE"
    ) |>
    mutate(
      TipoDigital = ifelse(
        test = (VALOR > 0),
        yes = !!DbCastToLogical(TRUE),
        no = !!DbCastToLogical(FALSE)
      )
    ) |> 
    group_by(SEQUENCIA_CLIENTE, DATA_REFERENCIA, TipoDigital) |> 
    summarise(
      QUANTIDADE = sum(QUANTIDADE, na.rm = TRUE)
    ) |> 
    ungroup() |>
    group_by(SEQUENCIA_CLIENTE, TipoDigital) |> 
    summarise(
      QUANTIDADE = APPROX_MEDIAN(QUANTIDADE)
    ) |> 
    ungroup() |> 
    mutate(
      QUANTIDADE = !!DbCastToInteger(QUANTIDADE, 4),
      VfpQtdDigital = ifelse(
        test = (TipoDigital == 1L),
        yes = "Financeiro",
        no = "Consulta"
      ),
    ) |>
    select(SEQUENCIA_CLIENTE, QUANTIDADE, VfpQtdDigital) |> 
    DbPivotWider(
      names_from = VfpQtdDigital,
      values_from = QUANTIDADE,
      values_fill = 0,
      names_prefix = "VfpQtdDigital"
    ) |> 
    DbCreateTableMemoryFromQuery(tabelaFeature, bindVariables = bindVariables)

  ## Registro da lineage
  # Grava as etapas de auditoria em im.ML_FEATURE_LINEAGE
  Publish_ML_FEATURE_LINEAGE(
    lineageName = "IM_ML_USO_DIGITAL",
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
