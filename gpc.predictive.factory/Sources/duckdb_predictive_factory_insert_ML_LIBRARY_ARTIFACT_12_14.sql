/*
#' @title Cópia dos artefatos 12 a 14 e do contrato 9 de ML_LIBRARY_ARTIFACT para o dk
#'
#' @description
#' Script incremental para o DuckDB nativo (`dk`): copia do Oracle (`ora`) os tipos de
#' artefato 12 a 14 e o contrato atualizado do tipo 9, depois de executado
#' `oracle_predictive_factory_insert_ML_LIBRARY_ARTIFACT_12_14.sql`.
#'
#' @details
#' Requer a conexão de `DuckdbConnection()`, com os catálogos `dk` e `ora` anexados.
#'
#' @references
#' 1. DUCKDB. *INSERT Statement*. https://duckdb.org/docs/sql/statements/insert
#'
#' @md
#'
#' @author
#' {{< include /docs/authors.qmd >}}
*/

-- Novos tipos de artefato
INSERT INTO dk.ML_LIBRARY_ARTIFACT BY NAME
SELECT * FROM ora.ML_LIBRARY_ARTIFACT WHERE ID_ML_LIBRARY_ARTIFACT BETWEEN 12 AND 14;

-- Contrato atualizado do tipo 9
UPDATE dk.ML_LIBRARY_ARTIFACT
SET ARTIFACT_CONTRACT = (SELECT ARTIFACT_CONTRACT FROM ora.ML_LIBRARY_ARTIFACT WHERE ID_ML_LIBRARY_ARTIFACT = 9)
WHERE ID_ML_LIBRARY_ARTIFACT = 9;
