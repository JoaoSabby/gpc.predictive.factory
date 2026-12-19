#' @title Gerar a Linhagem de Features de Composição de Dívida
#'
#' @usage
#' GenerateFeatureLineage_IM_ML_COMPOSICAO_DIVIDA(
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
#' Identifica os clientes válidos com conta de composição de dívida, consignada ou não
#' consignada, em algum mês da summary window.
#'
#' @details
#' As contas de composição de dívida são as dos subgrupos de gestão `11901` (consignada) e
#' `11902` (não consignada), obtidas da hierarquia `CONTA`, `PRODUTO_GESTAO_BIB` e
#' `SUBGRUPO_GESTAO_BIB` e gravadas na tabela temporária `IM_TMP_CDT_{SUFIXO}`. São
#' selecionados os clientes distintos com essas contas em `MTB_EFETIVO_MENSAL`, com
#' `COD_CONTA_BIB` positivo, na summary window.
#'
#' A função segue o contrato comum das lineages: monta o nome da tabela de saída
#' `IM_ML_COMPOSICAO_DIVIDA_{SUFIXO}`; quando `featureGenerationProcessed` é `TRUE`,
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
#' A tabela contém apenas os clientes em que a condição foi observada, com o indicador
#' igual a `TRUE`. Clientes ausentes da tabela recebem valor nulo nas colunas deste grupo
#' após a junção em `Generate_IM_ML_FEATURE_STORE()`.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(GenerateFeatureLineage_IM_ML_COMPOSICAO_DIVIDA,
#'   prefix = "##", code = FALSE, narrow = TRUE),
#'   "GenerateFeatureLineage_IM_ML_COMPOSICAO_DIVIDA_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(GenerateFeatureLineage_IM_ML_COMPOSICAO_DIVIDA,
#'   max_depth = 2, show_imports = "packages", lines = FALSE),
#'   "GenerateFeatureLineage_IM_ML_COMPOSICAO_DIVIDA_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto, em estágio homologado.
#'
#' @section Efeitos Colaterais:
#' - fecha as conexões de banco de dados ao final, inclusive em caso de erro, por meio de
#'   `on.exit(TerminateNodeRun())`;
#' - remove, se existir, e recria a tabela `IM_ML_COMPOSICAO_DIVIDA_{SUFIXO}` no Oracle.
#' - cria e remove a tabela temporária `IM_TMP_CDT_{SUFIXO}`, por meio de
#'   `DbCleanTablesMemory()`.
#' - grava o SQL das tabelas geradas em `ML_FEATURE_LINEAGE`, por meio de
#'   `Publish_ML_FEATURE_LINEAGE()`.
#'
#' @section Linhagem de Dados:
#' +---------------------+-------------------------------------------------------+
#' | Elemento            | Valor                                                 |
#' +=====================+=======================================================+
#' | Tabelas de origem   | `CONTA`, `PRODUTO_GESTAO_BIB`, `SUBGRUPO_GESTAO_BIB`, |
#' |                     | `MTB_EFETIVO_MENSAL`, `tabelaClientesValidos`         |
#' +---------------------+-------------------------------------------------------+
#' | Filtro de período   | `DATA_REFERENCIA` entre `dataFeaturesSummary` e       |
#' |                     | `dataFeaturesSnapshot`                                |
#' +---------------------+-------------------------------------------------------+
#' | Chave de junção     | `SEQUENCIA_CLIENTE`; `COD_CONTA_BIB` com `COD_CONTA`  |
#' +---------------------+-------------------------------------------------------+
#' | Tabelas temporárias | `IM_TMP_CDT_{SUFIXO}`                                 |
#' +---------------------+-------------------------------------------------------+
#' | Tabela de saída     | `IM_ML_COMPOSICAO_DIVIDA_{SUFIXO}`                    |
#' +---------------------+-------------------------------------------------------+
#'
#' @section Dicionário de Features:
#' +-----------------------------+------------------------------------------------------+
#' | Coluna                      | Descrição                                            |
#' +=============================+======================================================+
#' | `SEQUENCIA_CLIENTE`         | Identificador do cliente                             |
#' +-----------------------------+------------------------------------------------------+
#' | `VeqPossuiComposicaoDivida` | Lógico: `TRUE` para clientes com conta de composição |
#' |                             | de dívida na janela                                  |
#' +-----------------------------+------------------------------------------------------+
#'
#' @param tabelaClientesValidos Vetor de caracteres de comprimento 1 com o nome da tabela
#'   de clientes válidos (`IM_ML_CLIENTES_VALIDOS_{SUFIXO}`), usada para restringir a
#'   população por `semi_join()`.
#' @param sufixoTabela Vetor de caracteres; o primeiro elemento, em maiúsculas, compõe o
#'   nome da tabela de saída, como `"TREINO"` ou `"PREDICAO"`. Valor padrão de referência:
#'   `"TREINO"`, sobrescrito pelos pipelines.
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
#'   (`IM_ML_COMPOSICAO_DIVIDA_{SUFIXO}`).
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
#' tabelaFeature <- GenerateFeatureLineage_IM_ML_COMPOSICAO_DIVIDA(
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
GenerateFeatureLineage_IM_ML_COMPOSICAO_DIVIDA <- function(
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
  sufixoTabela <- str_to_upper(sufixoTabela[1])
  
  # Monta nome da tabela
  tabelaFeature <- str_c("IM_ML_COMPOSICAO_DIVIDA_", sufixoTabela)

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
  
  ## Criacao da tabela temporaria de contas
  # Tabelas temporarias
  tabelaTmpCDT <- str_c("IM_TMP_CDT_", sufixoTabela)
  
  # Tabela de conta
  # Guarda a auditoria de cada CTAS (steps), para registro da lineage
  lineageSteps <- list()
  lineageSteps[[length(lineageSteps) + 1L]] <- Db("CONTA") |> 
    select(COD_CONTA, COD_PRODUTO_GESTAO_BIB) |> 
    inner_join(
      Db("PRODUTO_GESTAO_BIB") |> 
        select(COD_PRODUTO_GESTAO, COD_SUBGRUPO_GESTAO) |>
        inner_join(
          Db("SUBGRUPO_GESTAO_BIB") |>
            select(COD_SUBGRUPO_GESTAO, COD_GRUPO_GESTAO_BIB),
          by = "COD_SUBGRUPO_GESTAO"
        ),
      by = c("COD_PRODUTO_GESTAO_BIB" = "COD_PRODUTO_GESTAO")
    ) |> 
    # Codigos que podem estar em tabela de configuracao tambem
    # SUBGRUPOS "COMPOSICAO DIVIDA-CONSIGNADA" E "COMPOSICAO DIVIDA-NAO CONSIG"
    filter(
      COD_SUBGRUPO_GESTAO %in% c(
        11901L, 11902L
      )
    ) |> 
    DbCast(
      COD_CONTA = DbCastTo_COD_CONTA_BIB(),
      COD_PRODUTO_GESTAO_BIB = DbCastTo_COD_PRODUTO_GESTAO_BIB(),
      COD_SUBGRUPO_GESTAO = DbCastTo_COD_SUBGRUPO_GESTAO(), 
      COD_GRUPO_GESTAO_BIB = DbCastTo_COD_GRUPO_GESTAO_BIB()
    ) |> 
    DbCreateTableMemoryFromQuery(tabelaTmpCDT, bindVariables = bindVariables)
  
  ## Selecao dos clientes e gravacao
  # Consulta clientes na tabela MTB_EFETIVO_MENSAL filtrando as datas inicial e final
  lineageSteps[[length(lineageSteps) + 1L]] <- Db("MTB_EFETIVO_MENSAL") |> 
    select(SEQUENCIA_CLIENTE, DATA_REFERENCIA, COD_CONTA_BIB) |> 
    filter(
      !is.na(COD_CONTA_BIB),
      (COD_CONTA_BIB > 0L),
      (DATA_REFERENCIA >= !!DbBindVariables("dataFeaturesSummary")),
      (DATA_REFERENCIA <= !!DbBindVariables("dataFeaturesSnapshot"))
    ) |> 
    semi_join(
      Db(tabelaClientesValidos),
      by = "SEQUENCIA_CLIENTE"
    ) |> 
    semi_join(
      Db(tabelaTmpCDT),
      by = c("COD_CONTA_BIB" = "COD_CONTA")
    ) |> 
    distinct(SEQUENCIA_CLIENTE) |> 
    transmute(
      SEQUENCIA_CLIENTE = !!DbCastTo_SEQUENCIA_CLIENTE(SEQUENCIA_CLIENTE),
      VeqPossuiComposicaoDivida = !!DbCastToLogical(TRUE)
    ) |> 
    DbCreateTableMemoryFromQuery(tabelaFeature, bindVariables = bindVariables)
  
  ## Remocao da tabela temporaria
  # Remove tabela temporaria
  DbCleanTablesMemory(tabelaTmpCDT)
  
  ## Registro da lineage
  # Grava as etapas de auditoria em im.ML_FEATURE_LINEAGE
  Publish_ML_FEATURE_LINEAGE(
    lineageName = "IM_ML_COMPOSICAO_DIVIDA",
    lineageSteps = lineageSteps,
    sufixoTabela = sufixoTabela,
    dataFeatures = dataFeatures,
    summaryWindow = summaryWindow,
    landmarkWindow = landmarkWindow
  )
  
  ## Retorno do nome da tabela
  # Retorna sucesso invisiveL
  return(invisible(tabelaFeature)) 
}
####
## Fim
#
