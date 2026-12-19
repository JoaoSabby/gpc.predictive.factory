#' @title Definir a Tabela de Clientes Válidos
#'
#' @usage
#' DefineValidCustomers(
#'   featureGenerationProcessed = FALSE,
#'   sufixoTabela = "TREINO",
#'   dataReferencia = "2026-05-01",
#'   summaryWindow = 6L,
#'   landmarkWindow = 36L,
#'   dataFeaturesSummary = "2025-12-01",
#'   dataFeaturesSnapshot = "2026-05-31",
#'   dataFeaturesLandmark = "2023-06-01"
#' )
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Cria no Oracle a tabela in-memory `IM_ML_CLIENTES_VALIDOS_{SUFIXO}` com a população de
#' clientes pessoa física elegíveis à modelagem ou à predição, isto é, ativos em todos os
#' meses da summary window.
#'
#' @details
#' A consulta é montada com `dbplyr` e executada integralmente no banco. Um cliente é
#' válido quando atende a todos os critérios:
#'
#' #. em `POS_KPI_CLIENTE_PF_MES`, possui `IND_ATIVO == "S"` e `IDADE` entre 0 e 120 em
#'    meses entre `dataFeaturesSummary` e `dataFeaturesSnapshot`;
#' #. em `CLIENTE`, possui `SEXO` igual a `"F"` ou `"M"`, `DATA_NASC_FUND` posterior a
#'    1905-12-31 e `DATA_OBITO` nula (cliente vivo) ou posterior a
#'    `dataFeaturesSnapshot`;
#' #. em `HISTORICO_CLIENTE`, possui registro no mesmo mês de referência;
#' #. em `CONTA_BANRISUL` na `dataReferencia`, não aparece somente como segundo titular
#'    (`SEQUENCIA_CLIENTE_TIT2`) sem nenhuma conta como titular;
#' #. o número de meses distintos que atendem aos critérios anteriores é igual a
#'    `summaryWindow`.
#'
#' Sendo \eqn{M_c} o conjunto de meses válidos do cliente \eqn{c} na janela, a condição
#' final é:
#' \deqn{|M_c| = a}
#' em que \eqn{a} é `summaryWindow`.
#'
#' ::: {.callout-note}
#' <i class="fa-solid fa-circle-info"></i> **Comparações com Nulos:**
#' No Oracle, uma comparação com nulo resulta em `UNKNOWN`, e uma condição `UNKNOWN` no
#' `WHERE` não retorna a linha. Por isso, o teste de óbito é
#' `is.na(DATA_OBITO) | DATA_OBITO > dataFeaturesSnapshot` (traduzido para
#' `DATA_OBITO IS NULL OR DATA_OBITO > ...`), que mantém os clientes sem data de óbito.
#' :::
#'
#' Quando `featureGenerationProcessed` é `TRUE`, a função retorna o nome da tabela sem
#' executar a consulta. Os argumentos `landmarkWindow`, `dataFeaturesLandmark` e
#' `dataFeaturesSnapshot` não são usados no corpo da função; os valores padrão são de
#' referência e são sobrescritos pelos nodes `tabelaClientesValidosTreino` e
#' `tabelaClientesValidosPredicao`.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(DefineValidCustomers, prefix = "##", code = FALSE,
#'   narrow = TRUE), "DefineValidCustomers_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(DefineValidCustomers, max_depth = 2,
#'   show_imports = "packages", lines = FALSE), "DefineValidCustomers_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto, em estágio homologado.
#'
#' @section Efeitos Colaterais:
#' - remove, se existir, e recria a tabela `IM_ML_CLIENTES_VALIDOS_{SUFIXO}` no Oracle,
#'   por meio de `DbCreateTableMemoryFromQuery()`.
#'
#' @section Linhagem de Dados:
#' +---------------------+--------------------------------------------------------------+
#' | Elemento            | Valor                                                        |
#' +=====================+==============================================================+
#' | Tabelas de origem   | `POS_KPI_CLIENTE_PF_MES`, `CLIENTE`, `HISTORICO_CLIENTE`,    |
#' |                     | `CONTA_BANRISUL`                                             |
#' +---------------------+--------------------------------------------------------------+
#' | Filtro de período   | `DATA_REFERENCIA` entre `dataFeaturesSummary` e              |
#' |                     | `dataFeaturesSnapshot`; `CONTA_BANRISUL` em `dataReferencia` |
#' +---------------------+--------------------------------------------------------------+
#' | Chave de junção     | `SEQUENCIA_CLIENTE` (e `DATA_REFERENCIA` com                 |
#' |                     | `HISTORICO_CLIENTE`)                                         |
#' +---------------------+--------------------------------------------------------------+
#' | Tabelas temporárias | nenhuma                                                      |
#' +---------------------+--------------------------------------------------------------+
#' | Tabela de saída     | `IM_ML_CLIENTES_VALIDOS_{SUFIXO}`                            |
#' +---------------------+--------------------------------------------------------------+
#'
#' @section Dicionário de Features:
#' +---------------------+-------------------------------------------------+
#' | Coluna              | Descrição                                       |
#' +=====================+=================================================+
#' | `SEQUENCIA_CLIENTE` | Identificador do cliente válido, convertido por |
#' |                     | `DbCastTo_SEQUENCIA_CLIENTE()`                  |
#' +---------------------+-------------------------------------------------+
#'
#' @param featureGenerationProcessed Lógico de comprimento 1. Quando `TRUE`, indica que a
#'   feature store já existe e a tabela não é recriada (padrão: `FALSE`).
#' @param sufixoTabela Vetor de caracteres; o primeiro elemento, em maiúsculas, compõe o
#'   nome da tabela, como `"TREINO"` ou `"PREDICAO"` (padrão: `"TREINO"`).
#' @param dataReferencia Data de referência usada no filtro de `CONTA_BANRISUL` (valor de
#'   referência: `"2026-05-01"`).
#' @param summaryWindow Inteiro com o número de meses que o cliente deve estar ativo
#'   (padrão: `6L`).
#' @param landmarkWindow Inteiro com a landmark window. Não utilizado no corpo da função
#'   (padrão: `36L`).
#' @param dataFeaturesSummary Data inicial da summary window (valor de referência:
#'   `"2025-12-01"`).
#' @param dataFeaturesSnapshot Data final da summary window, também usada no critério
#'   de óbito (valor de referência: `"2026-05-31"`).
#' @param dataFeaturesLandmark Data inicial da landmark window. Não utilizada no corpo da
#'   função (valor de referência: `"2023-06-01"`).
#'
#' @returns Vetor de caracteres de comprimento 1, invisível, com o nome da tabela
#'   `IM_ML_CLIENTES_VALIDOS_{SUFIXO}`.
#'
#' @family Feature Store
#'
#' @seealso \code{\link{BuildPipelineHistoricalData}},
#'   \code{\link{Generate_IM_ML_FEATURE_STORE}}, \code{\link[dbplyr]{dbplyr-package}}
#'
#' @references
#' Oracle Database In-Memory Guide.
#' \url{https://docs.oracle.com/en/database/oracle/oracle-database/19/inmem/}
#'
#' Oracle Database SQL Language Reference 19c: Nulls.
#' \url{https://docs.oracle.com/en/database/oracle/oracle-database/19/sqlrf/Nulls.html}
#'
#' dbplyr: A dplyr back end for databases.
#' \url{https://dbplyr.tidyverse.org/}
#'
#' @examples
#' \dontrun{
#' # Pré-condição: conexão Oracle disponível
#' tabelaClientesValidos <- DefineValidCustomers(
#'   featureGenerationProcessed = FALSE,
#'   sufixoTabela = "TREINO",
#'   dataReferencia = "2025-10-01",
#'   summaryWindow = 6L,
#'   dataFeaturesSummary = "2025-05-01",
#'   dataFeaturesSnapshot = "2025-10-31"
#' )
#' }
#'
#' @export
DefineValidCustomers <- function(
    featureGenerationProcessed = FALSE,
    sufixoTabela = "TREINO",
    dataReferencia = "2026-05-01",
    summaryWindow = 6L,
    landmarkWindow = 36L,
    dataFeaturesSummary = "2025-12-01",
    dataFeaturesSnapshot = "2026-05-31",
    dataFeaturesLandmark = "2023-06-01"
){
  
  ## Definicao do nome da tabela
  # Monta nome da tabela de clientes validos
  sufixoTabela <- str_to_upper(sufixoTabela[1L])
  tabelaClientesValidos <- str_c("IM_ML_CLIENTES_VALIDOS_", sufixoTabela)
  
  ## Retorno antecipado quando a feature store existe
  # Se ja processou
  if(featureGenerationProcessed){
    # Retorna tabela final 
    return(invisible(tabelaClientesValidos))
  }
  
  ## Selecao e gravacao dos clientes validos
  # Clientes ativos em todos os meses do periodo da janela de sumarizacao
  Db("POS_KPI_CLIENTE_PF_MES") |> 
    select(DATA_REFERENCIA, SEQUENCIA_CLIENTE, IDADE, IND_ATIVO) |>   
    filter(
      (IDADE >= 0L),
      (IDADE <= 120L),
      (IND_ATIVO == "S"),
      between(DATA_REFERENCIA, dataFeaturesSummary, dataFeaturesSnapshot)
    ) |> 
    semi_join(
      Db("CLIENTE") |> 
        select(SEQUENCIA_CLIENTE, DATA_OBITO, DATA_NASC_FUND, SEXO) |> 
        filter(
          (SEXO %in% c("F", "M")),
          (DATA_NASC_FUND > "1905-12-31"),
          (is.na(DATA_OBITO) | DATA_OBITO > dataFeaturesSnapshot)
        ),
      by = "SEQUENCIA_CLIENTE"
    ) |> 
    semi_join(
      Db("HISTORICO_CLIENTE") |> 
        select(DATA_REFERENCIA, SEQUENCIA_CLIENTE) |> 
        filter(
          between(DATA_REFERENCIA, dataFeaturesSummary, dataFeaturesSnapshot)
        ),
      by = c("DATA_REFERENCIA", "SEQUENCIA_CLIENTE")
    ) |> 
    anti_join(
      # Definir a subquery de Titular 2 (Simplificacao dos distincts)
      Db("CONTA_BANRISUL") |>
        filter(
          !is.na(SEQUENCIA_CLIENTE_TIT2),
          (DATA_REFERENCIA == dataReferencia)
        ) |>
        distinct(SEQUENCIA_CLIENTE = SEQUENCIA_CLIENTE_TIT2) |>
        anti_join(
          Db("CONTA_BANRISUL") |>
            filter(
              (DATA_REFERENCIA == dataReferencia)
            ) |> 
            distinct(SEQUENCIA_CLIENTE),
          by = "SEQUENCIA_CLIENTE"
        ),
      by = "SEQUENCIA_CLIENTE"
    ) |> 
    group_by(SEQUENCIA_CLIENTE) |>
    summarise(
      QtdMeses = n_distinct(DATA_REFERENCIA, na.rm = TRUE)
    ) |> 
    ungroup() |> 
    filter(
      (QtdMeses == summaryWindow)
    ) |>
    transmute(
      SEQUENCIA_CLIENTE = !!DbCastTo_SEQUENCIA_CLIENTE(SEQUENCIA_CLIENTE)
    ) |> 
    DbCreateTableMemoryFromQuery(nomeTabela = tabelaClientesValidos)
  
  ## Retorno do nome da tabela
  # Retorna tabela final 
  return(invisible(tabelaClientesValidos))
}
####
## Fim
#
