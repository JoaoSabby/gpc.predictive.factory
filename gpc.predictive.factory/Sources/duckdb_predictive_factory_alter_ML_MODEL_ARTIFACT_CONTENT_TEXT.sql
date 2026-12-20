/*
#' @title Conversão de dk.ML_MODEL_ARTIFACT.CONTENT_TEXT de BLOB para VARCHAR (DuckDB)
#'
#' @description
#' Script incremental para bases em que `dk.ML_MODEL_ARTIFACT` já existe com
#' `CONTENT_TEXT BLOB`: recria a tabela com `CONTENT_TEXT VARCHAR` (espelho do `CLOB` do
#' Oracle) e copia as linhas, com o texto decodificado de UTF-8 por `decode()`.
#'
#' @details
#' A tabela é recriada, e não alterada, porque o DuckDB não muda o tipo de coluna usada em
#' restrição `CHECK`. As restrições são as de
#' `duckdb_predictive_factory_create_tables_ML.sql`. Nenhuma tabela referencia
#' `dk.ML_MODEL_ARTIFACT`, então a remoção da tabela antiga não quebra chaves estrangeiras.
#' O catálogo `im` é recriado de `dk` em cada execução (`CreateMemoryTables()`). O Oracle
#' recebe a mesma mudança por `oracle_predictive_factory_alter_ML_MODEL_ARTIFACT_CONTENT_TEXT.sql`.
#'
#' @references
#' 1. DUCKDB. *Blob Functions*: decode.
#'     https://duckdb.org/docs/sql/functions/blob.html
#'
#' @md
#'
#' @author
#' {{< include /docs/authors.qmd >}}
*/

-- Tabela nova com CONTENT_TEXT em VARCHAR
CREATE TABLE dk.ML_MODEL_ARTIFACT_NOVA (
  ID_ML_MODEL_REGISTRY                     INTEGER        NOT NULL,
  ID_ML_LIBRARY_ARTIFACT                   INTEGER        NOT NULL,
  CONTENT_HASH256                          VARCHAR        NOT NULL,
  CONTENT_METADATA                         BLOB           NOT NULL,
  CONTENT_TEXT                             VARCHAR        ,
  CONTENT_JSON                             BLOB           ,
  CONTENT_RAW                              BLOB           ,
  CONTENT_RAW_COMPRESS                     BLOB           ,
  CONSTRAINT PK_ML_MODEL_ARTIFACT PRIMARY KEY (ID_ML_MODEL_REGISTRY, ID_ML_LIBRARY_ARTIFACT),
  CONSTRAINT FK_ML_MODEL_ARTIFACT_ML_MODEL_REGISTRY FOREIGN KEY (ID_ML_MODEL_REGISTRY) REFERENCES dk.ML_MODEL_REGISTRY (ID_ML_MODEL_REGISTRY),
  CONSTRAINT FK_ML_MODEL_ARTIFACT_ML_LIBRARY_ARTIFACT FOREIGN KEY (ID_ML_LIBRARY_ARTIFACT) REFERENCES dk.ML_LIBRARY_ARTIFACT (ID_ML_LIBRARY_ARTIFACT),
  CONSTRAINT CK_ML_MODEL_ARTIFACT_CONTENT_HASH256 CHECK ( regexp_matches(CONTENT_HASH256, '^[0-9a-f]{64}$') ),
  CONSTRAINT CK_ML_MODEL_ARTIFACT_CONTENT CHECK ( (CASE WHEN CONTENT_TEXT IS NOT NULL THEN 1 ELSE 0 END) + (CASE WHEN CONTENT_JSON IS NOT NULL THEN 1 ELSE 0 END) + (CASE WHEN CONTENT_RAW IS NOT NULL THEN 1 ELSE 0 END) + (CASE WHEN CONTENT_RAW_COMPRESS IS NOT NULL THEN 1 ELSE 0 END) = 1 ),
  CONSTRAINT CK_ML_MODEL_ARTIFACT_CONTENT_METADATA CHECK ( json_valid(decode(CONTENT_METADATA)) ),
  CONSTRAINT CK_ML_MODEL_ARTIFACT_CONTENT_JSON CHECK ( json_valid(decode(CONTENT_JSON)) )
);

-- Copia as linhas, com o texto decodificado de UTF-8
INSERT INTO dk.ML_MODEL_ARTIFACT_NOVA
SELECT ID_ML_MODEL_REGISTRY, ID_ML_LIBRARY_ARTIFACT, CONTENT_HASH256, CONTENT_METADATA,
       decode(CONTENT_TEXT), CONTENT_JSON, CONTENT_RAW, CONTENT_RAW_COMPRESS
  FROM dk.ML_MODEL_ARTIFACT;

-- Troca a tabela antiga pela nova
DROP TABLE dk.ML_MODEL_ARTIFACT;

ALTER TABLE dk.ML_MODEL_ARTIFACT_NOVA RENAME TO ML_MODEL_ARTIFACT;
