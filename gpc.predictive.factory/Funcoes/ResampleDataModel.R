#' @title Dividir os Dados de Modelagem em Treino, Validação, Holdout e Folds
#'
#' @usage
#' ResampleDataModel(
#'   dataModel,
#'   propHoldout = 1 - GetOption("predy_training_set_prop"),
#'   propValid = 0.2,
#'   nFolds = GetOption("predy_tune_num_folds"),
#'   seed = 42L
#' )
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Atribui a cada cliente de `im.DATA_MODEL` um papel na divisão da amostra
#' (`SPLIT_ROLE`) e um fold de validação cruzada (`FOLD_ID`), de forma estratificada
#' pelo TARGET e determinística, e grava o resultado em `im.SPLIT_SET`.
#'
#' @details
#' A ordem aleatória é dada por um hash, e não por um gerador de números
#' pseudoaleatórios: para o cliente \eqn{c},
#' \deqn{h(c) = \mathrm{md5}(\texttt{SEQUENCIA\_CLIENTE}_c \,\|\, \texttt{'|'} \,\|\, s)}
#' com semente \eqn{s} = `seed`. O mesmo cliente recebe sempre o mesmo papel, em
#' qualquer execução, servidor ou versão de pacote.
#'
#' Dentro de cada classe \eqn{k \in \{0, 1\}}, com \eqn{n_k} clientes ordenados por
#' \eqn{h}:
#'
#' 1. os primeiros \eqn{\mathrm{round}(n_k \cdot p_{holdout})} recebem `TEST` (holdout);
#' 1. entre os demais, ordenados pela mesma posição, os primeiros
#'     \eqn{\mathrm{round}(m_k \cdot p_{valid})} recebem `VALID` e o restante `TRAIN`;
#' 1. `FOLD_ID` \eqn{= ((r - 1) \bmod K) + 1}, em que \eqn{r} é a posição entre os não
#'     holdout e \eqn{K} = `nFolds`; o holdout fica com `FOLD_ID` nulo.
#'
#' | `SPLIT_ROLE` | Uso |
#' |---|---|
#' | `TRAIN` | ajuste do XGBoost no tuning (folds) e no modelo final |
#' | `VALID` | early stopping do XGBoost, no tuning e no modelo final |
#' | `TEST` | holdout: avaliação final, nunca visto no tuning nem na feature selection |
#'
#' Como `FOLD_ID` é atribuído pela posição cíclica, cada fold recebe a mesma proporção de
#' `TRAIN` e `VALID` e a mesma proporção de positivos. No fold \eqn{j} do tuning, o
#' ajuste usa `TRAIN` com `FOLD_ID` \eqn{\neq j}, o early stopping usa `VALID` com
#' `FOLD_ID` \eqn{\neq j} e a avaliação usa `FOLD_ID` \eqn{= j}.
#'
#' A validação é feita apenas por holdout e validação cruzada de `nFolds` folds, por
#' decisão do ambiente corporativo; Brito et al. (2024) usaram 100 folds.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(ResampleDataModel, prefix = "##", code = FALSE,
#'   narrow = TRUE), "ResampleDataModel_fluxo")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.2.0 do projeto, em substituição a
#' `rsample::initial_split()` e `rsample::vfold_cv()`, em estágio homologado.
#'
#' @section Efeitos Colaterais:
#' - recria a tabela `im.SPLIT_SET`.
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(ResampleDataModel, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "ResampleDataModel_dependencias")`
#'
#' @param dataModel Nome da tabela em `im` devolvido por `PreprocessFeatures()`.
#' @param propHoldout Proporção do holdout em cada classe (padrão: complemento da opção
#'   `predy_training_set_prop`, 0,10).
#' @param propValid Proporção de validação para early stopping entre os não holdout
#'   (padrão: `0.2`).
#' @param nFolds Inteiro com o número de folds (padrão: opção `predy_tune_num_folds`).
#' @param seed Inteiro concatenado à chave no hash (padrão: `42L`).
#'
#' @returns Vetor de caracteres `"SPLIT_SET"`, nome da tabela em `im`.
#'
#' @family Modelagem
#'
#' @seealso \code{\link{PreprocessFeatures}}, \code{\link{SelectFeatures}},
#'   \code{\link{TuneModel}}, \code{\link{Publish_ML_MODEL_TARGET}}
#'
#' @references
#' Kohavi, R. (1995). A study of cross-validation and bootstrap for accuracy estimation
#' and model selection. Proceedings of IJCAI 1995, 1137-1143.
#'
#' Brito, J. B. G. et al. (2024). A framework to improve churn prediction performance
#' in retail banking. Financial Innovation, 10, 17.
#' \url{https://doi.org/10.1186/s40854-023-00558-3}
#'
#' @examples
#' \dontrun{
#' ResampleDataModel(dataModel = "DATA_MODEL")
#' }
#'
#' @importFrom DBI dbExecute
#' @importFrom glue glue
#'
#' @export
ResampleDataModel <- function(
    dataModel,
    propHoldout = 1 - GetOption("predy_training_set_prop"),
    propValid = 0.2,
    nFolds = GetOption("predy_tune_num_folds"),
    seed = 42L
){
  ## Divisao estratificada e deterministica
  # Ordem por hash da chave dentro de cada classe do TARGET
  DBI::dbExecute(
    conn = DuckdbConnection(),
    statement = glue::glue("
      CREATE OR REPLACE TABLE im.SPLIT_SET AS
      WITH ORDEM AS (
        SELECT
          *,
          row_number() OVER (PARTITION BY TARGET ORDER BY md5(CAST(SEQUENCIA_CLIENTE AS VARCHAR) || '|' || '{as.integer(seed)}')) AS RN_CLASSE,
          count(*) OVER (PARTITION BY TARGET) AS N_CLASSE
        FROM im.{dataModel}
      ),
      HOLDOUT AS (
        SELECT *, RN_CLASSE <= round(N_CLASSE * {propHoldout}) AS EH_TESTE
        FROM ORDEM
      ),
      RESTANTE AS (
        SELECT
          *,
          row_number() OVER (PARTITION BY TARGET, EH_TESTE ORDER BY RN_CLASSE) AS RN_PARTE,
          count(*) OVER (PARTITION BY TARGET, EH_TESTE) AS N_PARTE
        FROM HOLDOUT
      )
      SELECT
        * EXCLUDE (RN_CLASSE, N_CLASSE, EH_TESTE, RN_PARTE, N_PARTE),
        CASE
          WHEN EH_TESTE THEN 'TEST'
          WHEN RN_PARTE <= round(N_PARTE * {propValid}) THEN 'VALID'
          ELSE 'TRAIN'
        END AS SPLIT_ROLE,
        CASE WHEN EH_TESTE THEN NULL ELSE CAST(((RN_PARTE - 1) % {as.integer(nFolds)}) + 1 AS INTEGER) END AS FOLD_ID
      FROM RESTANTE
    ")
  )

  ## Retorno
  # Retorna o nome da tabela em im
  return("SPLIT_SET")
}
####
## Fim
#
