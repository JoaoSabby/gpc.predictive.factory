#' @title Gerar a Linhagem de Features de Portabilidade de Crédito
#'
#' @usage
#' GenerateFeatureLineage_IM_ML_PORTABILIDADE_CREDITO(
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
#' Calcula, para cada cliente válido, as medianas mensais dos valores de portabilidade de
#' crédito de entrada e de saída na summary window, o valor líquido de saída e
#' indicadores do tipo de portabilidade.
#'
#' @details
#' Os pedidos de `PORTABILIDADE_BUO` com `VALOR_REF_SLD_CTB_DEV` positivo são
#' classificados pelo CNPJ base da instituição: `92702067` (Banrisul) identifica saída do
#' Banrisul; os demais, entrada no Banrisul. As etapas são:
#'
#' #. truncamento de `DATA_SOLICITACAO` ao mês;
#' #. remoção dos pedidos com valor igual ou superior ao percentil 99 \eqn{q_{0,99}}
#'    calculado sobre todos os pedidos da janela, por `DbQuantile()`;
#' #. soma por cliente, mês e sentido;
#' #. mediana aproximada por cliente e sentido;
#' #. pivotamento em colunas de entrada e saída, com zero para o sentido ausente.
#'
#' O valor líquido de saída é:
#' \deqn{V^{liq}_c = \tilde{S}_c - \tilde{E}_c}
#' em que \eqn{\tilde{S}_c} e \eqn{\tilde{E}_c} são as medianas mensais de saída e de
#' entrada.
#'
#' A função segue o contrato comum das lineages: monta o nome da tabela de saída
#' `IM_ML_PORTABILIDADE_CREDITO_{SUFIXO}`; quando `featureGenerationProcessed` é `TRUE`,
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
#' ::: {.callout-warning}
#' <i class="fa-solid fa-triangle-exclamation"></i> **Indicador Sempre Falso:**
#' `Vh5TipoPortabilidadeCredito_ES` é `TRUE` apenas quando entrada e saída são iguais a
#' zero. Após o pivotamento, todo cliente tem ao menos um dos valores positivo, de modo
#' que o indicador resulta sempre `FALSE`. Em
#' `GenerateFeatureLineage_IM_ML_PORTABILIDADE_SALARIO()`, o indicador equivalente exige
#' os dois valores positivos.
#' :::
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(GenerateFeatureLineage_IM_ML_PORTABILIDADE_CREDITO,
#'   prefix = "##", code = FALSE, narrow = TRUE),
#'   "GenerateFeatureLineage_IM_ML_PORTABILIDADE_CREDITO_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(GenerateFeatureLineage_IM_ML_PORTABILIDADE_CREDITO,
#'   max_depth = 2, show_imports = "packages", lines = FALSE),
#'   "GenerateFeatureLineage_IM_ML_PORTABILIDADE_CREDITO_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto, em estágio homologado.
#'
#' @section Efeitos Colaterais:
#' - fecha as conexões de banco de dados ao final, inclusive em caso de erro, por meio de
#'   `on.exit(TerminateNodeRun())`;
#' - remove, se existir, e recria a tabela `IM_ML_PORTABILIDADE_CREDITO_{SUFIXO}` no
#'   Oracle.
#' - grava o SQL das tabelas geradas em `ML_FEATURE_LINEAGE`, por meio de
#'   `Publish_ML_FEATURE_LINEAGE()`.
#'
#' @section Linhagem de Dados:
#' +---------------------+--------------------------------------------------+
#' | Elemento            | Valor                                            |
#' +=====================+==================================================+
#' | Tabelas de origem   | `PORTABILIDADE_BUO`, `tabelaClientesValidos`     |
#' +---------------------+--------------------------------------------------+
#' | Filtro de período   | `DATA_SOLICITACAO` entre `dataFeaturesSummary` e |
#' |                     | `dataFeaturesSnapshot`                           |
#' +---------------------+--------------------------------------------------+
#' | Chave de junção     | `SEQUENCIA_CLIENTE`                              |
#' +---------------------+--------------------------------------------------+
#' | Tabelas temporárias | nenhuma                                          |
#' +---------------------+--------------------------------------------------+
#' | Tabela de saída     | `IM_ML_PORTABILIDADE_CREDITO_{SUFIXO}`           |
#' +---------------------+--------------------------------------------------+
#'
#' @section Dicionário de Features:
#' +--------------------------------------------+----------------------------------------+
#' | Coluna                                     | Descrição                              |
#' +============================================+========================================+
#' | `SEQUENCIA_CLIENTE`                        | Identificador do cliente               |
#' +--------------------------------------------+----------------------------------------+
#' | `Vh5ValorPortabilidadeCreditoEntrada`      | Mediana mensal do valor de             |
#' |                                            | portabilidade de entrada; decimal (16, |
#' |                                            | 2)                                     |
#' +--------------------------------------------+----------------------------------------+
#' | `Vh5ValorPortabilidadeCreditoSaida`        | Mediana mensal do valor de             |
#' |                                            | portabilidade de saída; decimal (16,   |
#' |                                            | 2)                                     |
#' +--------------------------------------------+----------------------------------------+
#' | `Vh5TipoPortabilidadeCredito_E`            | Lógico: somente entrada (entrada       |
#' |                                            | positiva e saída zero)                 |
#' +--------------------------------------------+----------------------------------------+
#' | `Vh5TipoPortabilidadeCredito_S`            | Lógico: somente saída (entrada zero e  |
#' |                                            | saída positiva)                        |
#' +--------------------------------------------+----------------------------------------+
#' | `Vh5TipoPortabilidadeCredito_ES`           | Lógico: entrada e saída iguais a zero  |
#' +--------------------------------------------+----------------------------------------+
#' | `Vh5ValorLiquidoPortabilidadeCreditoSaida` | Saída menos entrada; decimal (10, 2)   |
#' +--------------------------------------------+----------------------------------------+
#' | `Vh5PossuiPortabilidadeCreditoSaida`       | Lógico: valor líquido de saída         |
#' |                                            | positivo                               |
#' +--------------------------------------------+----------------------------------------+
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
#'   (`IM_ML_PORTABILIDADE_CREDITO_{SUFIXO}`).
#'
#' @family Feature Lineage
#'
#' @seealso \code{\link{BuildPipelineHistoricalData}},
#'   \code{\link{Generate_IM_ML_FEATURE_STORE}}, \code{\link{TerminateNodeRun}}
#'
#' @references
#' Banco Central do Brasil. Portabilidade de crédito.
#' \url{https://www.bcb.gov.br/cidadaniafinanceira/portabilidade}
#'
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
#' tabelaFeature <- GenerateFeatureLineage_IM_ML_PORTABILIDADE_CREDITO(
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
GenerateFeatureLineage_IM_ML_PORTABILIDADE_CREDITO <- function(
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
  tabelaFeature <- str_c("IM_ML_PORTABILIDADE_CREDITO_", str_to_upper(sufixoTabela))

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
  # Busca dados
  # Guarda a auditoria de cada CTAS (steps), para registro da lineage
  lineageSteps <- list()
  lineageSteps[[length(lineageSteps) + 1L]] <- Db("PORTABILIDADE_BUO") |> 
    select(
      DATA_REFERENCIA = DATA_SOLICITACAO,
      SEQUENCIA_CLIENTE,
      Valor = VALOR_REF_SLD_CTB_DEV,
      CNPJ_Base = CNPJ_BASE_IFO
    ) |> 
    filter(
      (DATA_REFERENCIA >= !!DbBindVariables("dataFeaturesSummary")),
      (DATA_REFERENCIA <= !!DbBindVariables("dataFeaturesSnapshot")),
      (Valor > 0)
    ) |>
    semi_join(
      Db(tabelaClientesValidos),
      by = "SEQUENCIA_CLIENTE"
    ) |> 
    mutate(
      DATA_REFERENCIA = TRUNC(DATA_REFERENCIA,"MM"),
      CNPJ_Banrisul = ifelse(
        test = (CNPJ_Base == 92702067L), 
        yes = !!DbCastToLogical(TRUE), # Saida do Banrisul
        no = !!DbCastToLogical(FALSE)  # Entrada no Banrisul
      ),
      TetoValor = !!DbQuantile(Valor, 0.99)
    ) |> 
    filter(
      Valor < TetoValor
    ) |> 
    group_by(SEQUENCIA_CLIENTE, DATA_REFERENCIA, CNPJ_Banrisul) |> 
    summarise(
      Valor = sum(Valor, na.rm = TRUE)
    ) |> 
    ungroup() |> 
    group_by(SEQUENCIA_CLIENTE, CNPJ_Banrisul) |> 
    summarise(
      Valor = APPROX_MEDIAN(Valor) 
    ) |>   
    ungroup() |>
    mutate(
      Vh5TipoPortabilidadeCredito = ifelse(
        test = (CNPJ_Banrisul == 1L),
        yes = "Saida",
        no = "Entrada"
      )
    ) |> 
    select(-CNPJ_Banrisul) |> 
    DbPivotWider(
      names_from = Vh5TipoPortabilidadeCredito,
      values_from = Valor,
      valores = c("Entrada", "Saida"), # Categorias fixas: colunas sempre presentes
      values_fill = 0,
      names_prefix = "Vh5ValorPortabilidadeCredito"
    ) |> 
    mutate(
      SEQUENCIA_CLIENTE,
      Vh5TipoPortabilidadeCredito_E = ifelse(
        test = ((Vh5ValorPortabilidadeCreditoEntrada > 0) & (Vh5ValorPortabilidadeCreditoSaida == 0)),
        yes = !!DbCastToLogical(TRUE),
        no = !!DbCastToLogical(FALSE)
      ),
      Vh5TipoPortabilidadeCredito_S = ifelse(
        test = ((Vh5ValorPortabilidadeCreditoEntrada == 0) & (Vh5ValorPortabilidadeCreditoSaida > 0)),
        yes = !!DbCastToLogical(TRUE),
        no = !!DbCastToLogical(FALSE)
      ),
      Vh5TipoPortabilidadeCredito_ES = ifelse(
        test = ((Vh5ValorPortabilidadeCreditoEntrada == 0) & (Vh5ValorPortabilidadeCreditoSaida == 0)),
        yes = !!DbCastToLogical(TRUE),
        no = !!DbCastToLogical(FALSE)
      ),
      Vh5ValorLiquidoPortabilidadeCreditoSaida = (Vh5ValorPortabilidadeCreditoSaida - Vh5ValorPortabilidadeCreditoEntrada),
      Vh5PossuiPortabilidadeCreditoSaida = ifelse(
        test = (Vh5ValorLiquidoPortabilidadeCreditoSaida > 0),
        yes = !!DbCastToLogical(TRUE),
        no = !!DbCastToLogical(FALSE)
      )
    ) |> 
    DbCast(
      SEQUENCIA_CLIENTE = DbCastTo_SEQUENCIA_CLIENTE(),
      Vh5ValorPortabilidadeCreditoEntrada = DbCastToDouble(16, 2),
      Vh5ValorPortabilidadeCreditoSaida = DbCastToDouble(16, 2),
      Vh5TipoPortabilidadeCredito_E = DbCastToLogical(),
      Vh5TipoPortabilidadeCredito_S = DbCastToLogical(),
      Vh5TipoPortabilidadeCredito_ES = DbCastToLogical(),
      Vh5ValorLiquidoPortabilidadeCreditoSaida = DbCastToDouble(10, 2),
      Vh5PossuiPortabilidadeCreditoSaida = DbCastToLogical()
    ) |> 
    DbCreateTableMemoryFromQuery(tabelaFeature, bindVariables = bindVariables)
  
  ## Registro da lineage
  # Grava as etapas de auditoria em im.ML_FEATURE_LINEAGE
  Publish_ML_FEATURE_LINEAGE(
    lineageName = "IM_ML_PORTABILIDADE_CREDITO",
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
