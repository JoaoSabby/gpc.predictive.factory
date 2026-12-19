#' @title Gerar a Linhagem de Features de Fonte de Renda
#'
#' @usage
#' GenerateFeatureLineage_IM_ML_FONTE_RENDA(
#'   tabelaClientesValidos,
#'   sufixoTabela = "TREINO",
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
#' Soma, por cliente válido, o valor de rendimento e o valor de folha de pagamento na data
#' de referência, excluindo clientes sem renda e valores extremos.
#'
#' @details
#' Após a soma por cliente, são calculados os percentis 99 das duas somas com
#' `DbQuantile()`, \eqn{q_{0,99}^{R}} e \eqn{q_{0,99}^{F}}. Um cliente permanece na tabela
#' quando:
#' \deqn{(R_c > 0 \lor F_c > 0) \land R_c < q_{0,99}^{R} \land F_c < q_{0,99}^{F}}
#' em que \eqn{R_c} é o rendimento e \eqn{F_c} é a folha de pagamento do cliente.
#'
#' ::: {.callout-note}
#' <i class="fa-solid fa-circle-info"></i> **Tratamento de Extremos:**
#' Os valores extremos não são limitados ao percentil: os clientes acima do corte são
#' removidos da tabela e recebem nulos na feature store, assim como os clientes sem renda.
#' :::
#'
#' A função segue o contrato comum das lineages: monta o nome da tabela de saída
#' `IM_ML_FONTE_RENDA_{SUFIXO}`; quando `featureGenerationProcessed` é `TRUE`, retorna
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
#' `r flow_embed(flow_view(GenerateFeatureLineage_IM_ML_FONTE_RENDA,
#'   prefix = "##", code = FALSE, narrow = TRUE),
#'   "GenerateFeatureLineage_IM_ML_FONTE_RENDA_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(GenerateFeatureLineage_IM_ML_FONTE_RENDA,
#'   max_depth = 2, show_imports = "packages", lines = FALSE),
#'   "GenerateFeatureLineage_IM_ML_FONTE_RENDA_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto, em estágio homologado.
#'
#' @section Efeitos Colaterais:
#' - fecha as conexões de banco de dados ao final, inclusive em caso de erro, por meio de
#'   `on.exit(TerminateNodeRun())`;
#' - remove, se existir, e recria a tabela `IM_ML_FONTE_RENDA_{SUFIXO}` no Oracle.
#' - grava o SQL das tabelas geradas em `ML_FEATURE_LINEAGE`, por meio de
#'   `Publish_ML_FEATURE_LINEAGE()`.
#'
#' @section Linhagem de Dados:
#' +---------------------+----------------------------------------+
#' | Elemento            | Valor                                  |
#' +=====================+========================================+
#' | Tabelas de origem   | `FONTE_RENDA`, `tabelaClientesValidos` |
#' +---------------------+----------------------------------------+
#' | Filtro de período   | `DATA_REFERENCIA == dataFeatures`      |
#' +---------------------+----------------------------------------+
#' | Chave de junção     | `SEQUENCIA_CLIENTE`                    |
#' +---------------------+----------------------------------------+
#' | Tabelas temporárias | nenhuma                                |
#' +---------------------+----------------------------------------+
#' | Tabela de saída     | `IM_ML_FONTE_RENDA_{SUFIXO}`           |
#' +---------------------+----------------------------------------+
#'
#' @section Dicionário de Features:
#' +----------------------+----------------------------------------------------+
#' | Coluna               | Descrição                                          |
#' +======================+====================================================+
#' | `SEQUENCIA_CLIENTE`  | Identificador do cliente                           |
#' +----------------------+----------------------------------------------------+
#' | `Ve6ValorRendimento` | Soma de `VALOR_RENDIMENTO` no mês; decimal (12, 2) |
#' +----------------------+----------------------------------------------------+
#' | `Ve6ValorFolhaPgto`  | Soma de `VALOR_FOLHA_PGTO` no mês; decimal (12, 2) |
#' +----------------------+----------------------------------------------------+
#'
#' @param tabelaClientesValidos Vetor de caracteres de comprimento 1 com o nome da tabela
#'   de clientes válidos (`IM_ML_CLIENTES_VALIDOS_{SUFIXO}`), usada para restringir a
#'   população por `semi_join()`.
#' @param sufixoTabela Vetor de caracteres; o primeiro elemento, em maiúsculas, compõe o
#'   nome da tabela de saída, como `"TREINO"` ou `"PREDICAO"`. Valor padrão de referência:
#'   `"TREINO"`, sobrescrito pelos pipelines.
#' @param dataFeatures Data de referência dos preditores, no formato `"AAAA-MM-DD"`.
#' @param summaryWindow Inteiro com o número de meses da summary window. Compõe
#'   `bindVariables`, declarada no bloco PL/SQL do CTAS.
#' @param landmarkWindow Inteiro com o número de meses da landmark window. Compõe
#'   `bindVariables`, declarada no bloco PL/SQL do CTAS.
#' @param dataFeaturesSummary Data inicial da summary window, no formato
#'   `"AAAA-MM-DD"`. Compõe `bindVariables`, declarada no bloco PL/SQL do CTAS.
#' @param dataFeaturesSnapshot Data final da summary window, no formato `"AAAA-MM-DD"`.
#'   Compõe `bindVariables`, declarada no bloco PL/SQL do CTAS.
#' @param dataFeaturesLandmark Data inicial da landmark window, no formato
#'   `"AAAA-MM-DD"`. Compõe `bindVariables`, declarada no bloco PL/SQL do CTAS.
#'
#' @param featureGenerationProcessed Valor lógico de comprimento 1. Quando `TRUE`, a
#'   geração de features do contexto já está no Oracle Database; a função apenas
#'   devolve o nome da tabela, sem executar o SQL (padrão: `FALSE`).
#' @returns Vetor de caracteres de comprimento 1, invisível, com o nome da tabela criada
#'   (`IM_ML_FONTE_RENDA_{SUFIXO}`).
#'
#' @family Feature Lineage
#'
#' @seealso \code{\link{BuildPipelineHistoricalData}},
#'   \code{\link{Generate_IM_ML_FEATURE_STORE}}, \code{\link{TerminateNodeRun}}
#'
#' @references
#' Hyndman, R. J., & Fan, Y. (1996). Sample quantiles in statistical packages. The
#' American Statistician, 50(4), 361-365.
#' \url{https://doi.org/10.1080/00031305.1996.10473566}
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
#' tabelaFeature <- GenerateFeatureLineage_IM_ML_FONTE_RENDA(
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
GenerateFeatureLineage_IM_ML_FONTE_RENDA <- function(
    tabelaClientesValidos,
    sufixoTabela = "TREINO",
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
  tabelaFeature <- str_c("IM_ML_FONTE_RENDA_", str_to_upper(sufixoTabela))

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
  
  ## Agregacao, corte de extremos e gravacao
  # Carrega dados referentes a fonte de renda
  # Guarda a auditoria de cada CTAS (steps), para registro da lineage
  lineageSteps <- list()
  lineageSteps[[length(lineageSteps) + 1L]] <- Db("FONTE_RENDA") |> 
    filter(
      (DATA_REFERENCIA == !!DbBindVariables("dataFeatures"))
    ) |> 
    semi_join(
      Db(tabelaClientesValidos),
      by = "SEQUENCIA_CLIENTE"
    ) |> 
    group_by(SEQUENCIA_CLIENTE) |> 
    summarise(
      Ve6ValorRendimento = sum(VALOR_RENDIMENTO, na.rm = TRUE),
      Ve6ValorFolhaPgto = sum(VALOR_FOLHA_PGTO, na.rm = TRUE)
    ) |>
    ungroup() |> 
    mutate(
      TetoRendimento = !!DbQuantile(Ve6ValorRendimento, 0.99),
      TetoFolha = !!DbQuantile(Ve6ValorFolhaPgto, 0.99)
    ) |>
    filter(
      (Ve6ValorRendimento > 0 | Ve6ValorFolhaPgto > 0),
      (Ve6ValorRendimento < TetoRendimento),
      (Ve6ValorFolhaPgto < TetoFolha)
    ) |> 
    transmute(
      SEQUENCIA_CLIENTE = !!DbCastTo_SEQUENCIA_CLIENTE(SEQUENCIA_CLIENTE),
      Ve6ValorRendimento = !!DbCastToDouble(Ve6ValorRendimento, 12L, 2L),
      Ve6ValorFolhaPgto = !!DbCastToDouble(Ve6ValorFolhaPgto, 12L, 2L)
    ) |> 
    DbCreateTableMemoryFromQuery(tabelaFeature, bindVariables = bindVariables)
  
  ## Registro da lineage
  # Grava as etapas de auditoria em im.ML_FEATURE_LINEAGE
  Publish_ML_FEATURE_LINEAGE(
    lineageName = "IM_ML_FONTE_RENDA",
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
