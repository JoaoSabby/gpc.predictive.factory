/*
#' @title Comandos de criação das tabelas ML_* da execução no catálogo im
#'
#' @description
#' Gera, para cada tabela `ML_*` do banco nativo do DuckDB (`dk`), o comando que cria a
#' tabela correspondente no banco em memória (`im`), com a mesma estrutura e sem linhas.
#'
#' @details
#' O SQL do DuckDB não tem laço procedural; por isso, o script é uma consulta que devolve
#' um comando por tabela, e o laço é feito por `CreateMemoryTables()`, que executa cada
#' comando. As tabelas são lidas de `duckdb_tables()`, filtradas pelo catálogo `dk` e pelo
#' prefixo `ML_`, e cada comando tem a forma
#' `CREATE TABLE IF NOT EXISTS im.<TABELA> AS SELECT * FROM dk.<TABELA> WHERE 0 = 1`.
#' A cláusula `IF NOT EXISTS` preserva as tabelas na retomada de uma execução
#' interrompida, quando os nodes já concluídos não voltam a publicar em `im`. As tabelas
#' criadas por `CREATE TABLE ... AS SELECT` não herdam restrições nem valores padrão.
#'
#' @references
#' DuckDB. CREATE TABLE Statement: Create Table … As Select (CTAS).
#' https://duckdb.org/docs/sql/statements/create_table
#'
#' DuckDB. duckdb_tables.
#' https://duckdb.org/docs/sql/meta/duckdb_table_functions
#'
#' @md
#'
#' @author
#' {{< include /docs/authors.qmd >}}
*/
-- Um comando de criacao por tabela ML_* do banco nativo
SELECT
  'CREATE TABLE IF NOT EXISTS im.' || table_name ||
  ' AS SELECT * FROM dk.' || table_name || ' WHERE 0 = 1' AS COMANDO
FROM duckdb_tables()
WHERE database_name = 'dk'
  AND table_name LIKE 'ML\_%' ESCAPE '\'
ORDER BY table_name;

-- Fim
