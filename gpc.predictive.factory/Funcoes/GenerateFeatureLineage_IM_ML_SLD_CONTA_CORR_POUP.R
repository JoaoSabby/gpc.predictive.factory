#' @title Gerar a Linhagem de Features de Saldos em Conta Corrente e Poupança
#'
#' @usage
#' GenerateFeatureLineage_IM_ML_SLD_CONTA_CORR_POUP(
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
#' Calcula, para cada cliente válido, a mediana mensal dos saldos positivos em depósito à
#' vista e em poupança na summary window.
#'
#' @details
#' As contas são classificadas pela hierarquia `CONTA`, `PRODUTO_GESTAO_BIB` e
#' `SUBGRUPO_GESTAO_BIB`, restrita aos grupos de gestão `203` (depósito à vista) e `210`
#' (poupança), e gravadas na tabela temporária `IM_TMP_FILTRO_GRUPOS_{SUFIXO}`. Sobre os
#' registros de `MTB_EFETIVO_MENSAL` com `VALOR_PARCELA` positivo, os valores são somados
#' por cliente, mês e tipo de saldo e resumidos pela mediana aproximada. Após o
#' pivotamento, o tipo ausente recebe zero.
#'
#' ::: {.callout-note}
#' <i class="fa-solid fa-circle-info"></i> **Nomes das Colunas:**
#' O prefixo `VeqSaldo` é aplicado por `names_prefix` sobre valores que já começam com
#' `VeqSaldo`. Por isso, as colunas geradas são `VeqSaldoVeqSaldoContaCorrente` e
#' `VeqSaldoVeqSaldoPoupanca`.
#' :::
#'
#' A função segue o contrato comum das lineages: monta o nome da tabela de saída
#' `IM_ML_SLD_CONTA_CORR_POUP_{SUFIXO}`; quando `featureGenerationProcessed` é `TRUE`,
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
#' `r flow_embed(flow_view(GenerateFeatureLineage_IM_ML_SLD_CONTA_CORR_POUP,
#'   prefix = "##", code = FALSE, narrow = TRUE),
#'   "GenerateFeatureLineage_IM_ML_SLD_CONTA_CORR_POUP_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(GenerateFeatureLineage_IM_ML_SLD_CONTA_CORR_POUP,
#'   max_depth = 2, show_imports = "packages", lines = FALSE),
#'   "GenerateFeatureLineage_IM_ML_SLD_CONTA_CORR_POUP_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto, em estágio homologado.
#'
#' @section Efeitos Colaterais:
#' - fecha as conexões de banco de dados ao final, inclusive em caso de erro, por meio de
#'   `on.exit(TerminateNodeRun())`;
#' - remove, se existir, e recria a tabela `IM_ML_SLD_CONTA_CORR_POUP_{SUFIXO}` no Oracle.
#' - cria e remove a tabela temporária `IM_TMP_FILTRO_GRUPOS_{SUFIXO}`, por meio de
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
#' | Tabelas temporárias | `IM_TMP_FILTRO_GRUPOS_{SUFIXO}`                       |
#' +---------------------+-------------------------------------------------------+
#' | Tabela de saída     | `IM_ML_SLD_CONTA_CORR_POUP_{SUFIXO}`                  |
#' +---------------------+-------------------------------------------------------+
#'
#' @section Dicionário de Features:
#' +---------------------------------+-------------------------------------------------+
#' | Coluna                          | Descrição                                       |
#' +=================================+=================================================+
#' | `SEQUENCIA_CLIENTE`             | Identificador do cliente                        |
#' +---------------------------------+-------------------------------------------------+
#' | `VeqSaldoVeqSaldoContaCorrente` | Mediana mensal da soma dos saldos em depósito à |
#' |                                 | vista; decimal (10, 2)                          |
#' +---------------------------------+-------------------------------------------------+
#' | `VeqSaldoVeqSaldoPoupanca`      | Mediana mensal da soma dos saldos em poupança;  |
#' |                                 | decimal (10, 2)                                 |
#' +---------------------------------+-------------------------------------------------+
#'
#' Para cada tipo de saldo \eqn{t}: \eqn{\tilde{S}_{c,t} = \mathrm{mediana}_{m} \sum_{i
#' \in (c, m, t)} v_i}.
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
#'   (`IM_ML_SLD_CONTA_CORR_POUP_{SUFIXO}`).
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
#' tabelaFeature <- GenerateFeatureLineage_IM_ML_SLD_CONTA_CORR_POUP(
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
GenerateFeatureLineage_IM_ML_SLD_CONTA_CORR_POUP <- function(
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
  tabelaFeature <- str_c("IM_ML_SLD_CONTA_CORR_POUP_", sufixoTabela)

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
  # Nome da tabela temporaria com as contas dos grupos de interesse
  tabelaTmpFiltraGrupos <- str_c("IM_TMP_FILTRO_GRUPOS_", sufixoTabela)
  
  ## Criacao da tabela temporaria de contas
  # Filtro de GRUPOS "DEPOSITO A VISTA" E "POUPANCA"
  # Guarda a auditoria de cada CTAS (steps), para registro da lineage
  lineageSteps <- list()
  lineageSteps[[length(lineageSteps) + 1L]] <- Db("CONTA") |> 
    select(COD_CONTA, COD_PRODUTO_GESTAO_BIB) |> 
    inner_join(
      Db("PRODUTO_GESTAO_BIB") |> # PRODUTO_GESTAO_BIB
        select(COD_PRODUTO_GESTAO, COD_SUBGRUPO_GESTAO) |> 
        inner_join(
          Db("SUBGRUPO_GESTAO_BIB") |> 
            select(COD_SUBGRUPO_GESTAO,COD_GRUPO_GESTAO_BIB) |> 
            filter(
              COD_GRUPO_GESTAO_BIB %in% c(203L, 210L)
            ),
          by = "COD_SUBGRUPO_GESTAO"
        ),
      by = c("COD_PRODUTO_GESTAO_BIB" = "COD_PRODUTO_GESTAO")
    ) |> 
    # Codigos que podem estar em tabela de configuracao tambem
    # GRUPOS "DEPOSITO A VISTA" E "POUPANCA"
    DbCast(
      COD_CONTA = DbCastToInteger(8L),
      COD_PRODUTO_GESTAO_BIB = DbCastToInteger(7L), 
      COD_SUBGRUPO_GESTAO = DbCastToInteger(5L), 
      COD_GRUPO_GESTAO_BIB = DbCastToInteger(3L)
    ) |> 
    DbCreateTableMemoryFromQuery(tabelaTmpFiltraGrupos, bindVariables = bindVariables)
  
  ## Agregacao, pivotamento e gravacao
  # Gera dados
  lineageSteps[[length(lineageSteps) + 1L]] <- Db("MTB_EFETIVO_MENSAL") |> 
    select(SEQUENCIA_CLIENTE, DATA_REFERENCIA, COD_CONTA_BIB, VALOR_PARCELA) |> 
    filter(
      between(DATA_REFERENCIA, !!DbBindVariables("dataFeaturesSummary"), !!DbBindVariables("dataFeaturesSnapshot")),
      !is.na(COD_CONTA_BIB),
      (COD_CONTA_BIB > 0),
      !is.na(VALOR_PARCELA),
      (VALOR_PARCELA > 0)
    ) |>
    semi_join(
      Db(tabelaClientesValidos),
      by = "SEQUENCIA_CLIENTE"
    ) |> 
    inner_join(
      Db(tabelaTmpFiltraGrupos),
      by = c("COD_CONTA_BIB" = "COD_CONTA")
    ) |> 
    mutate(
      TipoSaldo = ifelse(
        test = (COD_GRUPO_GESTAO_BIB == 203L),
        yes = !!DbCastToLogical(TRUE), # VeqSaldoContaCorrente
        no = !!DbCastToLogical(FALSE)  # VeqSaldoPoupanca
      )
    ) |> 
    group_by(SEQUENCIA_CLIENTE, DATA_REFERENCIA, TipoSaldo) |> 
    summarise(
      Valor = sum(VALOR_PARCELA, na.rm = TRUE)
    ) |> 
    ungroup() |>
    group_by(SEQUENCIA_CLIENTE, TipoSaldo) |> 
    summarise(
      Valor = APPROX_MEDIAN(Valor)
    ) |> 
    ungroup() |> 
    transmute(
      SEQUENCIA_CLIENTE, 
      VeqSaldo = ifelse(
        test = (TipoSaldo == 1L),
        yes = "VeqSaldoContaCorrente",
        no = "VeqSaldoPoupanca"
      ),
      Valor
    ) |> 
    DbPivotWider(
      names_from = VeqSaldo,
      values_from = Valor,
      valores = c("VeqSaldoContaCorrente", "VeqSaldoPoupanca"), # Categorias fixas
      values_fill = 0,
      names_prefix = "VeqSaldo"
    ) |> 
    DbCast(
      SEQUENCIA_CLIENTE = DbCastTo_SEQUENCIA_CLIENTE(),
      VeqSaldoVeqSaldoContaCorrente  = DbCastToDouble(10L, 2L),
      VeqSaldoVeqSaldoPoupanca = DbCastToDouble(10L, 2L)
    ) |> 
    DbCreateTableMemoryFromQuery(tabelaFeature, bindVariables = bindVariables)
  
  ## Remocao da tabela temporaria
  # Remove tabela temporaria
  DbCleanTablesMemory(tabelaTmpFiltraGrupos)
  
  ## Registro da lineage
  # Grava as etapas de auditoria em im.ML_FEATURE_LINEAGE
  Publish_ML_FEATURE_LINEAGE(
    lineageName = "IM_ML_SLD_CONTA_CORR_POUP",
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
