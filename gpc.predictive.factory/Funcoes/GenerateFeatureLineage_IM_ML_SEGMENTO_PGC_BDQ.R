#' @title Gerar a Linhagem de Features de Segmento PGC
#'
#' @usage
#' GenerateFeatureLineage_IM_ML_SEGMENTO_PGC_BDQ(
#'   tabelaClientesValidos = "IM_ML_CLIENTES_VALIDOS_TREINO",
#'   sufixoTabela = "TREINO",
#'   dataFeatures = "2026-01-01",
#'   summaryWindow = 6L,
#'   landmarkWindow = 36L,
#'   dataFeaturesSummary = "2025-08-01",
#'   dataFeaturesSnapshot = "2026-01-31",
#'   dataFeaturesLandmark = "2023-02-01",
#'   featureGenerationProcessed = FALSE
#' )
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Seleciona, na data de referência, a descrição do segmento PGC de cada cliente válido em
#' `POS_CLIENTE_SEGMENTO_PGC_BDQ`, com espaços substituídos por underline.
#'
#' @details
#' Antes da consulta, `ConferirETL("POS_KPI_C")` verifica a carga da tabela de origem. São
#' excluídos os registros com `COD_SEGMENTO_PGC == 999`. A descrição é convertida para
#' texto de até 22 caracteres.
#'
#' A função segue o contrato comum das lineages: monta o nome da tabela de saída
#' `IM_ML_SEGMENTO_PGC_BDQ_{SUFIXO}`; quando `featureGenerationProcessed` é `TRUE`,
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
#' Espera-se um registro por cliente no mês. Clientes ausentes da tabela recebem valor
#' nulo nas colunas deste grupo após a junção em `Generate_IM_ML_FEATURE_STORE()`.
#'
#' ::: {.callout-important}
#' <i class="fa-solid fa-circle-exclamation"></i> **Encadeamento Interrompido:**
#' A linha `arrange(desc(DATA_REFERENCIA))` não termina com o operador `|>`. O R
#' interpreta a consulta como duas expressões: a primeira ordena a tabela e é descartada;
#' a segunda chama `filter()` sem dados de entrada, o que termina com erro. Por isso, a
#' tabela de saída não é criada.
#' :::
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(GenerateFeatureLineage_IM_ML_SEGMENTO_PGC_BDQ,
#'   prefix = "##", code = FALSE, narrow = TRUE),
#'   "GenerateFeatureLineage_IM_ML_SEGMENTO_PGC_BDQ_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(GenerateFeatureLineage_IM_ML_SEGMENTO_PGC_BDQ,
#'   max_depth = 2, show_imports = "packages", lines = FALSE),
#'   "GenerateFeatureLineage_IM_ML_SEGMENTO_PGC_BDQ_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto, em estágio homologado.
#'
#' @section Efeitos Colaterais:
#' - fecha as conexões de banco de dados ao final, inclusive em caso de erro, por meio de
#'   `on.exit(TerminateNodeRun())`;
#' - remove, se existir, e recria a tabela `IM_ML_SEGMENTO_PGC_BDQ_{SUFIXO}` no Oracle.
#' - grava o SQL das tabelas geradas em `ML_FEATURE_LINEAGE`, por meio de
#'   `Publish_ML_FEATURE_LINEAGE()`.
#'
#' @section Linhagem de Dados:
#' +---------------------+---------------------------------------------------------+
#' | Elemento            | Valor                                                   |
#' +=====================+=========================================================+
#' | Tabelas de origem   | `POS_CLIENTE_SEGMENTO_PGC_BDQ`, `tabelaClientesValidos` |
#' +---------------------+---------------------------------------------------------+
#' | Filtro de período   | `DATA_REFERENCIA == dataFeatures`                       |
#' +---------------------+---------------------------------------------------------+
#' | Chave de junção     | `SEQUENCIA_CLIENTE`                                     |
#' +---------------------+---------------------------------------------------------+
#' | Tabelas temporárias | nenhuma                                                 |
#' +---------------------+---------------------------------------------------------+
#' | Tabela de saída     | `IM_ML_SEGMENTO_PGC_BDQ_{SUFIXO}`                       |
#' +---------------------+---------------------------------------------------------+
#'
#' @section Dicionário de Features:
#' +---------------------+--------------------------------------------------------------+
#' | Coluna              | Descrição                                                    |
#' +=====================+==============================================================+
#' | `SEQUENCIA_CLIENTE` | Identificador do cliente                                     |
#' +---------------------+--------------------------------------------------------------+
#' | `Segmento`          | Descrição do segmento PGC com underline no lugar de espaços; |
#' |                     | texto de até 22 caracteres                                   |
#' +---------------------+--------------------------------------------------------------+
#'
#' @param tabelaClientesValidos Vetor de caracteres de comprimento 1 com o nome da tabela
#'   de clientes válidos (`IM_ML_CLIENTES_VALIDOS_{SUFIXO}`), usada para restringir a
#'   população por `semi_join()`. Valor padrão de referência:
#'   `"IM_ML_CLIENTES_VALIDOS_TREINO"`, sobrescrito pelos pipelines.
#' @param sufixoTabela Vetor de caracteres; o primeiro elemento, em maiúsculas, compõe o
#'   nome da tabela de saída, como `"TREINO"` ou `"PREDICAO"`. Valor padrão de referência:
#'   `"TREINO"`, sobrescrito pelos pipelines.
#' @param dataFeatures Data de referência dos preditores, no formato `"AAAA-MM-DD"`. Valor
#'   padrão de referência: `"2026-01-01"`, sobrescrito pelos pipelines.
#' @param summaryWindow Inteiro com o número de meses da summary window. Compõe
#'   `bindVariables`, declarada no bloco PL/SQL do CTAS. Valor padrão de referência: `6L`,
#'   sobrescrito pelos pipelines.
#' @param landmarkWindow Inteiro com o número de meses da landmark window. Compõe
#'   `bindVariables`, declarada no bloco PL/SQL do CTAS. Valor padrão de referência:
#'   `36L`, sobrescrito pelos pipelines.
#' @param dataFeaturesSummary Data inicial da summary window, no formato
#'   `"AAAA-MM-DD"`. Compõe `bindVariables`, declarada no bloco PL/SQL do CTAS. Valor
#'   padrão de referência:
#'   `"2025-08-01"`, sobrescrito pelos pipelines.
#' @param dataFeaturesSnapshot Data final da summary window, no formato `"AAAA-MM-DD"`.
#'   Compõe `bindVariables`, declarada no bloco PL/SQL do CTAS. Valor padrão de
#'   referência: `"2026-01-31"`, sobrescrito pelos pipelines.
#' @param dataFeaturesLandmark Data inicial da landmark window, no formato
#'   `"AAAA-MM-DD"`. Compõe `bindVariables`, declarada no bloco PL/SQL do CTAS. Valor
#'   padrão de referência:
#'   `"2023-02-01"`, sobrescrito pelos pipelines.
#'
#' @param featureGenerationProcessed Valor lógico de comprimento 1. Quando `TRUE`, a
#'   geração de features do contexto já está no Oracle Database; a função apenas
#'   devolve o nome da tabela, sem executar o SQL (padrão: `FALSE`).
#' @returns Vetor de caracteres de comprimento 1, invisível, com o nome da tabela criada
#'   (`IM_ML_SEGMENTO_PGC_BDQ_{SUFIXO}`).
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
#' tabelaFeature <- GenerateFeatureLineage_IM_ML_SEGMENTO_PGC_BDQ(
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
GenerateFeatureLineage_IM_ML_SEGMENTO_PGC_BDQ <- function(
    tabelaClientesValidos = "IM_ML_CLIENTES_VALIDOS_TREINO",
    sufixoTabela = "TREINO",
    dataFeatures = "2026-01-01",
    summaryWindow = 6L,
    landmarkWindow = 36L,
    dataFeaturesSummary = "2025-08-01",
    dataFeaturesSnapshot = "2026-01-31",
    dataFeaturesLandmark = "2023-02-01",
    featureGenerationProcessed = FALSE
){

  ## Registro da finalizacao de seguranca
  # Define finalizacao da execucao
  on.exit(TerminateNodeRun())
  
  ## Definicao do nome da tabela
  # Sufixo em maiusculo
  sufixoTabela <- str_to_upper(sufixoTabela[1L])
  
  # Monta nome da tabela
  tabelaFeature <- str_c("IM_ML_SEGMENTO_PGC_BDQ_", str_to_upper(sufixoTabela))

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
  ## Verificacao da carga da tabela de origem
  ConferirETL("POS_KPI_C")
  ## Selecao do segmento e gravacao
  # Guarda a auditoria de cada CTAS (steps), para registro da lineage
  lineageSteps <- list()
  # Busca dados
  lineageSteps[[length(lineageSteps) + 1L]] <- Db("POS_CLIENTE_SEGMENTO_PGC_BDQ") |> 
    arrange(desc(DATA_REFERENCIA)) |> 
    filter(
      (COD_SEGMENTO_PGC != 999L),
      (DATA_REFERENCIA == !!DbBindVariables("dataFeatures"))
    ) |>
    select(
      SEQUENCIA_CLIENTE, DESC_SEGMENTO_PGC
    ) |> 
    semi_join(
      Db(tabelaClientesValidos),
      by = "SEQUENCIA_CLIENTE"
    ) |> 
    mutate(
      DESC_SEGMENTO_PGC = str_replace_all(
        string = DESC_SEGMENTO_PGC, 
        pattern = " ",
        replacement = "_"
      )
    ) |>          
    transmute(
      SEQUENCIA_CLIENTE = !!DbCastTo_SEQUENCIA_CLIENTE(SEQUENCIA_CLIENTE),
      Segmento = !!DbCastToCharacter(DESC_SEGMENTO_PGC, 22L)
    ) |> 
    DbCreateTableMemoryFromQuery(tabelaFeature, bindVariables = bindVariables)

  ## Registro da lineage
  # Grava as etapas de auditoria em im.ML_FEATURE_LINEAGE
  Publish_ML_FEATURE_LINEAGE(
    lineageName = "IM_ML_SEGMENTO_PGC_BDQ",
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
