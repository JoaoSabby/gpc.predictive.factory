#' @title Gerar a Linhagem de Features de Margem de Contribuição
#'
#' @usage
#' GenerateFeatureLineage_IM_ML_BHL_MARGEM_CONTRIBUICAO(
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
#' Calcula, para cada cliente válido, medianas mensais da quantidade de produtos, do valor
#' efetivo e da margem de contribuição, e a variabilidade mensal da margem, a partir da
#' tabela `BHL_MARGEM_CONTRIBUICAO` na summary window.
#'
#' @details
#' A agregação é feita em dois níveis. Primeiro, por cliente e mês, sobre os registros com
#' `IND_VLR == 1`. Em seguida, por cliente, sobre a série mensal. Sendo \eqn{M_c} o
#' conjunto de meses com registro do cliente \eqn{c} na summary window:
#' \deqn{\tilde{x}_c = \mathrm{mediana}_{m \in M_c}\left(\sum_{i \in (c, m)} x_i\right)}
#' A mediana é calculada por `APPROX_MEDIAN` do Oracle, que é aproximada.
#'
#' ::: {.callout-note}
#' <i class="fa-solid fa-circle-info"></i> **Meses sem Registro:**
#' Meses sem registro não são preenchidos com zero: a mediana e o desvio padrão usam
#' apenas os meses presentes em \eqn{M_c}. O desvio padrão é nulo quando o cliente tem um
#' único mês.
#' :::
#'
#' A função segue o contrato comum das lineages: monta o nome da tabela de saída
#' `IM_ML_BHL_MARGEM_CONTRIBUICAO_{SUFIXO}`; quando `featureGenerationProcessed` é `TRUE`,
#' retorna esse nome sem executar, pois a geração do contexto já foi publicada; caso
#' contrário, executa cada etapa no Oracle por `dbplyr` e grava o resultado com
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
#' `r flow_embed(flow_view(GenerateFeatureLineage_IM_ML_BHL_MARGEM_CONTRIBUICAO,
#'   prefix = "##", code = FALSE, narrow = TRUE),
#'   "GenerateFeatureLineage_IM_ML_BHL_MARGEM_CONTRIBUICAO_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(GenerateFeatureLineage_IM_ML_BHL_MARGEM_CONTRIBUICAO,
#'   max_depth = 2, show_imports = "packages", lines = FALSE),
#'   "GenerateFeatureLineage_IM_ML_BHL_MARGEM_CONTRIBUICAO_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto, em estágio homologado.
#'
#' @section Efeitos Colaterais:
#' - fecha as conexões de banco de dados ao final, inclusive em caso de erro, por meio de
#'   `on.exit(TerminateNodeRun())`;
#' - remove, se existir, e recria a tabela `IM_ML_BHL_MARGEM_CONTRIBUICAO_{SUFIXO}` no
#'   Oracle.
#' - grava o SQL das tabelas geradas em `ML_FEATURE_LINEAGE`, por meio de
#'   `Publish_ML_FEATURE_LINEAGE()`.
#'
#' @section Linhagem de Dados:
#' +---------------------+----------------------------------------------------+
#' | Elemento            | Valor                                              |
#' +=====================+====================================================+
#' | Tabelas de origem   | `BHL_MARGEM_CONTRIBUICAO`, `tabelaClientesValidos` |
#' +---------------------+----------------------------------------------------+
#' | Filtro de período   | `DATA_REFERENCIA` entre `dataFeaturesSummary` e    |
#' |                     | `dataFeaturesSnapshot`                             |
#' +---------------------+----------------------------------------------------+
#' | Chave de junção     | `SEQUENCIA_CLIENTE`                                |
#' +---------------------+----------------------------------------------------+
#' | Tabelas temporárias | nenhuma                                            |
#' +---------------------+----------------------------------------------------+
#' | Tabela de saída     | `IM_ML_BHL_MARGEM_CONTRIBUICAO_{SUFIXO}`           |
#' +---------------------+----------------------------------------------------+
#'
#' @section Dicionário de Features:
#' +----------------------------+-------------------------------------------------------+
#' | Coluna                     | Descrição                                             |
#' +============================+=======================================================+
#' | `SEQUENCIA_CLIENTE`        | Identificador do cliente                              |
#' +----------------------------+-------------------------------------------------------+
#' | `VerQtdProdutos`           | Mediana mensal do número de produtos BACEN distintos  |
#' |                            | (`COD_PRODUTO_BACEN`); inteiro                        |
#' +----------------------------+-------------------------------------------------------+
#' | `VerTotalMensalVlrEfetivo` | Mediana mensal da soma de `VLR_EFETIVO`; decimal (12, |
#' |                            | 2)                                                    |
#' +----------------------------+-------------------------------------------------------+
#' | `VerSdMensalVlrMc`         | Desvio padrão amostral da soma mensal de `VLR_MC`;    |
#' |                            | decimal (12, 4)                                       |
#' +----------------------------+-------------------------------------------------------+
#' | `VerTotalMensalVlrMc`      | Mediana mensal da soma de `VLR_MC`; decimal (12, 2)   |
#' +----------------------------+-------------------------------------------------------+
#'
#' O desvio padrão segue \eqn{s_c = \sqrt{\frac{1}{|M_c|-1}\sum_{m \in M_c}(y_{c,m} -
#' \bar{y}_c)^2}}, em que \eqn{y_{c,m}} é a soma mensal de `VLR_MC`.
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
#'   (`IM_ML_BHL_MARGEM_CONTRIBUICAO_{SUFIXO}`).
#'
#' @family Feature Lineage
#'
#' @seealso \code{\link{BuildPipelineHistoricalData}},
#'   \code{\link{Generate_IM_ML_FEATURE_STORE}}, \code{\link{TerminateNodeRun}}
#'
#' @references
#' Oracle Database SQL Language Reference: APPROX_MEDIAN.
#' \url{https://docs.oracle.com/en/database/oracle/oracle-database/19/sqlrf/}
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
#' tabelaFeature <- GenerateFeatureLineage_IM_ML_BHL_MARGEM_CONTRIBUICAO(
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
GenerateFeatureLineage_IM_ML_BHL_MARGEM_CONTRIBUICAO <- function(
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
  sufixoTabela <- str_to_upper(sufixoTabela[1])
  
  # Monta nome da tabela
  tabelaFeature <- str_c("IM_ML_BHL_MARGEM_CONTRIBUICAO_", str_to_upper(sufixoTabela))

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
  
  ## Agregacao mensal e por cliente
  # Gera preditores da tabela BHL_MARGEM_CONTRIBUICAO 
  # Guarda a auditoria de cada CTAS (steps), para registro da lineage
  lineageSteps <- list()
  lineageSteps[[length(lineageSteps) + 1L]] <- Db("BHL_MARGEM_CONTRIBUICAO") |>
    filter(
      (IND_VLR == 1L),
      between(DATA_REFERENCIA, !!DbBindVariables("dataFeaturesSummary"), !!DbBindVariables("dataFeaturesSnapshot"))
    ) |>  
    select(
      DATA_REFERENCIA,
      SEQUENCIA_CLIENTE, 
      COD_PRODUTO_BACEN,
      VLR_EFETIVO,
      VLR_MC
    ) |> 
    semi_join(
      Db(tabelaClientesValidos),
      by = "SEQUENCIA_CLIENTE"
    ) |> 
    group_by(DATA_REFERENCIA, SEQUENCIA_CLIENTE) |> 
    summarize(
      VerQtdProdutos = n_distinct(COD_PRODUTO_BACEN, na.rm = TRUE),
      VerTotalMensalVlrEfetivo = sum(VLR_EFETIVO, na.rm = TRUE),
      VerTotalMensalVlrMc = sum(VLR_MC, na.rm = TRUE)
    ) |> 
    ungroup() |> 
    group_by(SEQUENCIA_CLIENTE) |> 
    summarize(
      VerQtdProdutos = APPROX_MEDIAN(VerQtdProdutos),
      VerTotalMensalVlrEfetivo = APPROX_MEDIAN(VerTotalMensalVlrEfetivo),
      VerSdMensalVlrMc = sd(VerTotalMensalVlrMc, na.rm = TRUE),
      VerTotalMensalVlrMc = APPROX_MEDIAN(VerTotalMensalVlrMc)
    ) |> 
    ungroup() |> 
    DbCast(
      VerQtdProdutos = DbCastToInteger(2L),
      VerTotalMensalVlrEfetivo = DbCastToDouble(12L, 2L),
      VerSdMensalVlrMc = DbCastToDouble(12L, 4L),
      VerTotalMensalVlrMc = DbCastToDouble(12L, 2L)
    ) |> 
    DbCreateTableMemoryFromQuery(tabelaFeature, bindVariables = bindVariables)
  
  ## Registro da lineage
  # Grava as etapas de auditoria em im.ML_FEATURE_LINEAGE
  Publish_ML_FEATURE_LINEAGE(
    lineageName = "IM_ML_BHL_MARGEM_CONTRIBUICAO",
    lineageSteps = lineageSteps,
    sufixoTabela = sufixoTabela,
    dataFeatures = dataFeatures,
    summaryWindow = summaryWindow,
    landmarkWindow = landmarkWindow
  )
  
  ## Retorno do nome da tabela
  # Retorna nome da tabela
  return(invisible(tabelaFeature))
}
####
## Fim
#
