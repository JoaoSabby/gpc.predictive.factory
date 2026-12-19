#' @title Gerar a Linhagem de Features de Cartão de Crédito
#'
#' @usage
#' GenerateFeatureLineage_IM_ML_CARTAO_CREDITO(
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
#' Identifica, na data de referência, se o cliente válido possui cartão de crédito e se
#' utiliza o limite do cartão, a partir dos saldos de `MTB_EFETIVO_MENSAL` classificados
#' pela hierarquia de gestão BIB.
#'
#' @details
#' A classificação das contas BIB une `CONTA`, `PRODUTO_GESTAO_BIB` e
#' `SUBGRUPO_GESTAO_BIB`:
#'
#' - possui cartão: contas do grupo de gestão `105` (cartão de crédito);
#' - usa cartão: contas do subgrupo `30107` (limite de cartão de crédito), considerando
#'   apenas `VALOR_PARCELA > 0`.
#'
#' Os dois conjuntos são somados por cliente e unidos por `full_join()`. Cada indicador é
#' `TRUE` quando a soma correspondente existe, e `FALSE` quando o cliente aparece apenas
#' no outro conjunto.
#'
#' A função segue o contrato comum das lineages: monta o nome da tabela de saída
#' `IM_ML_CARTAO_CREDITO_{SUFIXO}`; quando `featureGenerationProcessed` é `TRUE`, retorna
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
#' A tabela contém apenas clientes com pelo menos uma das condições. Clientes ausentes da
#' tabela recebem valor nulo nas colunas deste grupo após a junção em
#' `Generate_IM_ML_FEATURE_STORE()`.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(GenerateFeatureLineage_IM_ML_CARTAO_CREDITO,
#'   prefix = "##", code = FALSE, narrow = TRUE),
#'   "GenerateFeatureLineage_IM_ML_CARTAO_CREDITO_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(GenerateFeatureLineage_IM_ML_CARTAO_CREDITO,
#'   max_depth = 2, show_imports = "packages", lines = FALSE),
#'   "GenerateFeatureLineage_IM_ML_CARTAO_CREDITO_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto, em estágio homologado.
#'
#' @section Efeitos Colaterais:
#' - fecha as conexões de banco de dados ao final, inclusive em caso de erro, por meio de
#'   `on.exit(TerminateNodeRun())`;
#' - remove, se existir, e recria a tabela `IM_ML_CARTAO_CREDITO_{SUFIXO}` no Oracle.
#' - grava o SQL das tabelas geradas em `ML_FEATURE_LINEAGE`, por meio de
#'   `Publish_ML_FEATURE_LINEAGE()`.
#'
#' @section Linhagem de Dados:
#' +---------------------+------------------------------------------------------+
#' | Elemento            | Valor                                                |
#' +=====================+======================================================+
#' | Tabelas de origem   | `MTB_EFETIVO_MENSAL`, `CONTA`, `PRODUTO_GESTAO_BIB`, |
#' |                     | `SUBGRUPO_GESTAO_BIB`, `tabelaClientesValidos`       |
#' +---------------------+------------------------------------------------------+
#' | Filtro de período   | `DATA_REFERENCIA == dataFeatures`                    |
#' +---------------------+------------------------------------------------------+
#' | Chave de junção     | `SEQUENCIA_CLIENTE`; `COD_CONTA_BIB` com `COD_CONTA` |
#' +---------------------+------------------------------------------------------+
#' | Tabelas temporárias | nenhuma                                              |
#' +---------------------+------------------------------------------------------+
#' | Tabela de saída     | `IM_ML_CARTAO_CREDITO_{SUFIXO}`                      |
#' +---------------------+------------------------------------------------------+
#'
#' @section Dicionário de Features:
#' +-----------------------+-----------------------------------------------------------+
#' | Coluna                | Descrição                                                 |
#' +=======================+===========================================================+
#' | `SEQUENCIA_CLIENTE`   | Identificador do cliente                                  |
#' +-----------------------+-----------------------------------------------------------+
#' | `VeqTemCartaoCredito` | Lógico: cliente com saldo em conta do grupo de gestão 105 |
#' +-----------------------+-----------------------------------------------------------+
#' | `VeqUsaCartaoCredito` | Lógico: cliente com valor positivo no subgrupo 30107      |
#' +-----------------------+-----------------------------------------------------------+
#'
#' @param tabelaClientesValidos Vetor de caracteres de comprimento 1 com o nome da tabela
#'   de clientes válidos (`IM_ML_CLIENTES_VALIDOS_{SUFIXO}`), usada para restringir a
#'   população por `semi_join()`.
#' @param sufixoTabela Vetor de caracteres; o primeiro elemento, em maiúsculas, compõe o
#'   nome da tabela de saída, como `"TREINO"` ou `"PREDICAO"`. Valor padrão de referência:
#'   `""`, sobrescrito pelos pipelines.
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
#'   (`IM_ML_CARTAO_CREDITO_{SUFIXO}`).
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
#' tabelaFeature <- GenerateFeatureLineage_IM_ML_CARTAO_CREDITO(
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
GenerateFeatureLineage_IM_ML_CARTAO_CREDITO <- function(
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
  tabelaFeature <- str_c("IM_ML_CARTAO_CREDITO_", str_to_upper(sufixoTabela))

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
  
  ## Classificacao das contas BIB
  # Filtro de BIBs com PRODUTO_GESTAO_BIB e SUBGRUPO_GESTAO_BIB  
  contasBibFiltro <- Db("CONTA") |>
    select(COD_CONTA, COD_PRODUTO_GESTAO_BIB) |> 
    inner_join(
      Db("PRODUTO_GESTAO_BIB") |>
        select(COD_PRODUTO_GESTAO, COD_SUBGRUPO_GESTAO) |> 
        inner_join(
          Db("SUBGRUPO_GESTAO_BIB") |>
            select(COD_SUBGRUPO_GESTAO, COD_GRUPO_GESTAO_BIB),
          by = 'COD_SUBGRUPO_GESTAO'
        ),
      by = c('COD_PRODUTO_GESTAO_BIB' = 'COD_PRODUTO_GESTAO')
    )
  
  # Codigos que podem estar em tabela de configuracao tambem
  # GRUPO    105  	CARTAO CREDITO (tem cartao de credito)
  contasBibPossuiCartaoCredito <- contasBibFiltro |> 
    filter(
      COD_GRUPO_GESTAO_BIB == 105L
    )
  
  # SUBGRUPO 30107	LIMITE CARTAO DE CREDITO (usa cartao de credito)
  contasBibUsaCartaoCredito <- contasBibFiltro |> 
    filter(
      COD_SUBGRUPO_GESTAO == 30107L
    )
  
  ## Selecao dos saldos do mes de referencia
  clientesFiltro <- Db("MTB_EFETIVO_MENSAL") |>
    filter(
      (DATA_REFERENCIA == !!DbBindVariables("dataFeatures"))
    ) |> 
    select(SEQUENCIA_CLIENTE, COD_CONTA_BIB, VALOR_PARCELA) |> 
    semi_join(
      Db(tabelaClientesValidos),
      by = "SEQUENCIA_CLIENTE"
    )
  
  # Clientes que possuem cartao de credito, pelas contas BIB vinculadas
  dadosCartaoPossui <- clientesFiltro |>
    inner_join(
      contasBibPossuiCartaoCredito,
      by = c('COD_CONTA_BIB' = 'COD_CONTA')
    ) |> 
    group_by(SEQUENCIA_CLIENTE) |> 
    summarise(
      VALOR_TEM = sum(VALOR_PARCELA, na.rm = TRUE)
    ) |> 
    ungroup()
  
  dadosCartaoUsa <- clientesFiltro |> 
    filter(
      # Necessario filtrar valor > 0 pois existem registros com valor zero que nao devem ser retornados
      VALOR_PARCELA > 0
    ) |> 
    inner_join(
      contasBibUsaCartaoCredito,
      by = c('COD_CONTA_BIB' = 'COD_CONTA')
    ) |> 
    group_by(SEQUENCIA_CLIENTE) |> 
    summarise(
      VALOR_USA = sum(VALOR_PARCELA, na.rm = TRUE)
    ) |> 
    ungroup() 
  
  ## Montagem dos indicadores e gravacao
  # Guarda a auditoria de cada CTAS (steps), para registro da lineage
  lineageSteps <- list()
  lineageSteps[[length(lineageSteps) + 1L]] <- dadosCartaoPossui |> 
    full_join(
      dadosCartaoUsa,
      by = "SEQUENCIA_CLIENTE"
    ) |> 
    semi_join(
      Db(tabelaClientesValidos),
      by = "SEQUENCIA_CLIENTE"
    ) |> 
    transmute(
      SEQUENCIA_CLIENTE,
      VeqTemCartaoCredito = ifelse(
        test = !is.na(VALOR_TEM),
        yes = !!DbCastToLogical(TRUE),
        no = !!DbCastToLogical(FALSE)
      ),
      VeqUsaCartaoCredito = ifelse(
        test = !is.na(VALOR_USA),
        yes = !!DbCastToLogical(TRUE),
        no = !!DbCastToLogical(FALSE)
      )
    ) |> 
    DbCast(
      SEQUENCIA_CLIENTE = DbCastTo_SEQUENCIA_CLIENTE(),
      VeqTemCartaoCredito = DbCastToLogical(),
      VeqUsaCartaoCredito = DbCastToLogical()
    ) |>
    DbCreateTableMemoryFromQuery(tabelaFeature, bindVariables = bindVariables)
  
  ## Registro da lineage
  # Grava as etapas de auditoria em im.ML_FEATURE_LINEAGE
  Publish_ML_FEATURE_LINEAGE(
    lineageName = "IM_ML_CARTAO_CREDITO",
    lineageSteps = lineageSteps,
    sufixoTabela = sufixoTabela,
    dataFeatures = dataFeatures,
    summaryWindow = summaryWindow,
    landmarkWindow = landmarkWindow
  )
  
  ## Retorno do nome da tabela
  # Nome da tabela 
  return(invisible(tabelaFeature))
}
####
## Fim
#
