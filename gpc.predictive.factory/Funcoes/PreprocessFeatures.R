#' @title Aplicar o Data Preprocessing aos Dados Históricos
#'
#' @usage
#' PreprocessFeatures(historicalData)
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Grava em `im.DATA_MODEL` os dados históricos com missing values imputation, em SQL
#' no DuckDB em memória.
#'
#' @details
#' `dataModel` é o terceiro estado das features, no nível do modelo: dados
#' transformados, ainda sem divisão. As expressões de imputação são montadas por
#' `BuildImputationSelect()`: zero para numéricas e lógicas e a categoria `'NA'` para
#' texto.
#'
#' O one-hot encoding não ocorre aqui: as categorias são fixadas na feature selection,
#' sobre a porção de treino, e aplicadas pela projeção SQL do artefato
#' `SELECT_FEATURES_FILTER`. Isso evita que categorias observadas apenas no holdout
#' influenciem a definição da matriz do modelo (data leakage).
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(PreprocessFeatures, prefix = "##", code = FALSE,
#'   narrow = TRUE), "PreprocessFeatures_fluxo")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto e revista na versão 0.2.0 (execução em
#' SQL no DuckDB; one-hot transferido para a projeção da feature selection), em estágio
#' homologado.
#'
#' @section Efeitos Colaterais:
#' - recria a tabela `im.DATA_MODEL`.
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(PreprocessFeatures, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "PreprocessFeatures_dependencias")`
#'
#' @param historicalData Nome da tabela em `im` devolvido por
#'   `ConsolidateHistoricalData()`.
#'
#' @returns Vetor de caracteres `"DATA_MODEL"`, nome da tabela em `im`.
#'
#' @family Modelagem
#'
#' @seealso \code{\link{BuildImputationSelect}}, \code{\link{ResampleDataModel}},
#'   \code{\link{SelectFeatures}}
#'
#' @references
#' Kuhn, M., & Johnson, K. (2019). Feature Engineering and Selection: A Practical
#' Approach for Predictive Models. Chapman & Hall/CRC.
#' \url{https://doi.org/10.1201/9781315108230}
#'
#' @examples
#' \dontrun{
#' PreprocessFeatures(historicalData = "HISTORICAL_DATA")
#' }
#'
#' @importFrom DBI dbExecute
#' @importFrom glue glue
#'
#' @export
PreprocessFeatures <- function(historicalData){
  ## Lista de selecao com imputacao
  # Expressoes por tipo de coluna
  selecao <- BuildImputationSelect(tabela = historicalData)

  ## Gravacao
  # Cria im.DATA_MODEL
  DBI::dbExecute(
    conn = DuckdbConnection(),
    statement = glue::glue("
      CREATE OR REPLACE TABLE im.DATA_MODEL AS
      SELECT {paste(selecao, collapse = ',\n  ')}
      FROM im.{historicalData}
    ")
  )

  ## Retorno
  # Retorna o nome da tabela em im
  return("DATA_MODEL")
}
####
## Fim
#
