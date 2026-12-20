/*
#' @title Conversão de ML_MODEL_ARTIFACT.CONTENT_TEXT de BLOB para CLOB (Oracle)
#'
#' @description
#' Script incremental para bases em que `ML_MODEL_ARTIFACT` já existe com
#' `CONTENT_TEXT BLOB`: converte a coluna para `CLOB`, preservando o conteúdo (texto UTF-8)
#' e o armazenamento SecureFile da criação (`LOB_ML_MODEL_ARTIFACT_CONTENT_TEXT`).
#'
#' @details
#' O Oracle não converte `BLOB` em `CLOB` por `ALTER TABLE ... MODIFY`. Etapas:
#'
#' 1. Cria a coluna temporária `CONTENT_TEXT_TMP CLOB` e copia o conteúdo, convertido de
#'    UTF-8 por `TO_CLOB(blob, NLS_CHARSET_ID('AL32UTF8'))`.
#' 1. Remove a restrição `CK_ML_MODEL_ARTIFACT_CONTENT` e a coluna `CONTENT_TEXT`.
#' 1. Recria `CONTENT_TEXT CLOB`, com o mesmo armazenamento da criação, e copia o conteúdo
#'    de volta.
#' 1. Remove a coluna temporária e recria a restrição.
#'
#' A tabela fica sem a restrição de conteúdo único entre as etapas 2 e 4; execute sem
#' carga concorrente. O `CONTENT_HASH256` não muda, pois é calculado sobre os bytes UTF-8.
#' O catálogo `dk` recebe a mesma mudança por
#' `duckdb_predictive_factory_alter_ML_MODEL_ARTIFACT_CONTENT_TEXT.sql`.
#'
#' @references
#' 1. ORACLE. *Oracle Database SQL Language Reference 19c*: TO_CLOB (bfile|blob).
#'     https://docs.oracle.com/en/database/oracle/oracle-database/19/sqlrf/TO_CLOB-bfile-blob.html
#'
#' @md
#'
#' @author
#' {{< include /docs/authors.qmd >}}
*/

-- Coluna temporaria com o texto convertido de UTF-8
ALTER TABLE ML_MODEL_ARTIFACT ADD (CONTENT_TEXT_TMP CLOB);

UPDATE ML_MODEL_ARTIFACT
   SET CONTENT_TEXT_TMP = TO_CLOB(CONTENT_TEXT, NLS_CHARSET_ID('AL32UTF8'))
 WHERE CONTENT_TEXT IS NOT NULL;

COMMIT;

-- Remove a restricao de conteudo unico e a coluna BLOB
ALTER TABLE ML_MODEL_ARTIFACT DROP CONSTRAINT CK_ML_MODEL_ARTIFACT_CONTENT;

ALTER TABLE ML_MODEL_ARTIFACT DROP (CONTENT_TEXT);

-- Recria CONTENT_TEXT como CLOB, com o armazenamento da criacao
ALTER TABLE ML_MODEL_ARTIFACT ADD (CONTENT_TEXT CLOB)
LOB (CONTENT_TEXT) STORE AS SECUREFILE LOB_ML_MODEL_ARTIFACT_CONTENT_TEXT (
  TABLESPACE BDQ_001_DUUD
  DISABLE STORAGE IN ROW
  RETENTION AUTO
  DEDUPLICATE
  COMPRESS HIGH
  DECRYPT
  NOCACHE
  LOGGING
);

UPDATE ML_MODEL_ARTIFACT
   SET CONTENT_TEXT = CONTENT_TEXT_TMP
 WHERE CONTENT_TEXT_TMP IS NOT NULL;

COMMIT;

-- Remove a coluna temporaria e recria a restricao
ALTER TABLE ML_MODEL_ARTIFACT DROP (CONTENT_TEXT_TMP);

ALTER TABLE ML_MODEL_ARTIFACT ADD CONSTRAINT CK_ML_MODEL_ARTIFACT_CONTENT CHECK (
  NVL2(CONTENT_TEXT, 1, 0) +
  NVL2(CONTENT_JSON, 1, 0) +
  NVL2(CONTENT_RAW,  1, 0) +
  NVL2(CONTENT_RAW_COMPRESS, 1, 0) = 1
) ENABLE VALIDATE;
