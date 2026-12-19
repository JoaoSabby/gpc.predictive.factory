/*
#' @title Configuração da sessão Oracle para processamento OLAP
#'
#' @description
#' Configura a sessão do Oracle Database 19c (19.32 EE) para processamento OLAP de alto
#' volume, priorizando throughput, leitura analítica, junções, semijunções, agregações e
#' operações paralelas, com resultados exatos.
#'
#' @details
#' O script é um bloco PL/SQL anônimo com uma sequência de `ALTER SESSION`. É lido por
#' `ConexaoDB()` (`gpc.gerais`) a partir do caminho indicado na variável de ambiente
#' `R_ORACLE_OLAP_SESSION` e executado em cada conexão aberta fora do RStudio, isto é,
#' na execução em lote do pipeline.
#'
#' O perfil permite ao Cost-Based Optimizer explorar adaptive plans, Auto DOP, partition
#' pruning, partition-wise join, bloom filters, predicate pushdown, `HASH JOIN`,
#' `HASH JOIN SEMI`, `TABLE ACCESS INMEMORY FULL`, `KEY VECTOR` e `VECTOR GROUP BY`
#' quando o custo e a forma da consulta forem favoráveis. As frentes configuradas são:
#'
#' 1. paralelismo: Parallel DML, DDL e Query, Auto DOP limitado à CPU;
#' 1. otimizador: `ALL_ROWS`, planos adaptativos, dynamic sampling nível 4 e custos de
#'     índice neutros;
#' 1. In-Memory: uso da In-Memory Column Store pela sessão, nos recursos disponíveis na
#'     licença do Enterprise Edition 19.32;
#' 1. transformações: star transformation e query rewrite apoiado em restrições `RELY`;
#' 1. resultados exatos: nenhuma agregação, contagem distinta ou percentil aproximado;
#' 1. planos e cache: SQL Plan Baselines existentes usados e não capturados, result cache
#'     manual e `CURSOR_SHARING = EXACT`;
#' 1. formatos: datas e números independentes da configuração do cliente.
#'
#' O script não altera parâmetros de instância nem o dimensionamento ou a população da
#' In-Memory Column Store, não habilita `INMEMORY_OPTIMIZED_ARITHMETIC` nem recursos
#' exclusivos de Exadata, como Smart Scan e CellMemory. Configurações que dependem de
#' `ALTER SYSTEM`, de licenças adicionais ou de hardware Exadata são administradas pelo
#' DBA. O approximate query processing fica desligado para impedir a alteração
#' silenciosa dos valores de features, métricas e agregações do pipeline.
#'
#' Pré-requisitos:
#'
#' 1. Oracle Database Enterprise Edition 19c com privilégio para `ALTER SESSION`;
#' 1. objetos `INMEMORY` populados quando o plano depender da In-Memory Column Store;
#' 1. recursos de Parallel Execution dimensionados pelo DBA;
#' 1. estatísticas representativas das tabelas permanentes e temporárias.
#'
#' Histórico: criado em 01/10/2026 (João B. G. de Brito, Marketing Analytics, UFRGS, e
#' Renan Peres, Inteligência de Dados, Banrisul); comentários corrigidos em 03/12/2026.
#'
#' @references
#' Oracle. Oracle Database SQL Language Reference 19c: ALTER SESSION.
#' https://docs.oracle.com/en/database/oracle/oracle-database/19/sqlrf/ALTER-SESSION.html
#'
#' Oracle. Oracle Database Reference 19c: Initialization Parameters.
#' https://docs.oracle.com/en/database/oracle/oracle-database/19/refrn/
#'
#' Oracle. Oracle Database VLDB and Partitioning Guide 19c.
#' https://docs.oracle.com/en/database/oracle/oracle-database/19/vldbg/
#'
#' @md
#'
#' @author
#' {{< include /docs/authors.qmd >}}
*/

BEGIN
  -- Habilita Parallel DML para INSERT, UPDATE, DELETE e MERGE elegiveis.
  -- Permite que INSERT APPEND utilize processos PX tambem na etapa de gravacao.
  EXECUTE IMMEDIATE 'ALTER SESSION ENABLE PARALLEL DML';

  -- Habilita Parallel DDL para operacoes estruturais que suportam paralelismo.
  -- Favorece criacao e manutencao de objetos grandes quando o Oracle julgar aplicavel.
  EXECUTE IMMEDIATE 'ALTER SESSION ENABLE PARALLEL DDL';

  -- Habilita Parallel Query para scans, joins e agregacoes elegiveis.
  -- Permite que o CBO utilize processos PX sem forcar paralelismo em toda consulta.
  EXECUTE IMMEDIATE 'ALTER SESSION ENABLE PARALLEL QUERY';

  -- Habilita Auto DOP, statement queuing e In-Memory Parallel Execution.
  -- Permite ao Oracle escolher o DOP conforme custo, recursos e disponibilidade.
  EXECUTE IMMEDIATE 'ALTER SESSION SET PARALLEL_DEGREE_POLICY = AUTO';

  -- Limita o Auto DOP pela capacidade de CPU reconhecida pela instancia.
  -- Evita que o otimizador escolha um grau sem limite relacionado ao hardware.
  EXECUTE IMMEDIATE 'ALTER SESSION SET PARALLEL_DEGREE_LIMIT = CPU';

  -- Mantem automatico o limiar minimo para uma query ser candidata a Auto DOP.
  -- Evita paralelizar operacoes pequenas cujo custo de coordenacao superaria o ganho.
  EXECUTE IMMEDIATE 'ALTER SESSION SET PARALLEL_MIN_TIME_THRESHOLD = AUTO';

  -- Otimiza o custo total da consulta, priorizando throughput do conjunto completo.
  -- E o modo adequado para OLAP, full scans, joins extensos e grandes agregacoes.
  EXECUTE IMMEDIATE 'ALTER SESSION SET OPTIMIZER_MODE = ALL_ROWS';

  -- Dimensiona automaticamente workareas de HASH JOIN, SORT e GROUP BY na PGA.
  -- Evita limites manuais que podem provocar uso prematuro de TEMP.
  -- Tambem evita desperdicio de PGA em workareas superdimensionadas.
  EXECUTE IMMEDIATE 'ALTER SESSION SET WORKAREA_SIZE_POLICY = AUTO';

  -- Permite que a sessao utilize objetos populados na In-Memory Column Store.
  -- Favorece TABLE ACCESS INMEMORY FULL, vector processing e filtros em memoria.
  EXECUTE IMMEDIATE 'ALTER SESSION SET INMEMORY_QUERY = ENABLE';

  -- Faz o CBO considerar o menor custo dos caminhos de acesso In-Memory.
  -- Habilita o modelo de custo associado a IM scans, bloom filters e table expansion.
  EXECUTE IMMEDIATE 'ALTER SESSION SET OPTIMIZER_INMEMORY_AWARE = TRUE';

  -- Permite star transformation quando a forma da query e o custo forem favoraveis.
  -- Favorece esquemas estrela com filtros seletivos aplicados antes do acesso a fato.
  EXECUTE IMMEDIATE 'ALTER SESSION SET STAR_TRANSFORMATION_ENABLED = TRUE';

  -- Permite query rewrite quando houver materialized views semanticamente equivalentes.
  -- O CBO compara o custo do SQL original com o custo da alternativa reescrita.
  EXECUTE IMMEDIATE 'ALTER SESSION SET QUERY_REWRITE_ENABLED = TRUE';

  -- Confia nas restricoes declaradas com RELY e nas dimensoes, mesmo sem validacao,
  -- como as chaves estrangeiras RELY DISABLE NOVALIDATE das tabelas ML_*.
  -- Nao utiliza materialized views desatualizadas (stale), como faria STALE_TOLERATED.
  EXECUTE IMMEDIATE 'ALTER SESSION SET QUERY_REWRITE_INTEGRITY = TRUSTED';

  -- Mantem a coleta padrao necessaria aos mecanismos de autogerenciamento do Oracle.
  -- Evita o overhead adicional de STATISTICS_LEVEL ALL durante processamento normal.
  EXECUTE IMMEDIATE 'ALTER SESSION SET STATISTICS_LEVEL = TYPICAL';

  -- Habilita planos adaptativos para escolher alternativas durante a execucao.
  -- Permite adaptar join method e parallel distribution com evidencias de runtime.
  EXECUTE IMMEDIATE 'ALTER SESSION SET OPTIMIZER_ADAPTIVE_PLANS = TRUE';

  -- Permite que as decisoes adaptativas sejam aplicadas e nao apenas reportadas.
  -- TRUE coletaria dados de adaptacao sem substituir a alternativa inicial do plano.
  EXECUTE IMMEDIATE 'ALTER SESSION SET OPTIMIZER_ADAPTIVE_REPORTING_ONLY = FALSE';

  -- Mantem adaptive statistics desativado, conforme o padrao recomendado no 19c.
  -- Evita maior custo de parse e variacao de cardinalidade por mecanismos adicionais.
  EXECUTE IMMEDIATE 'ALTER SESSION SET OPTIMIZER_ADAPTIVE_STATISTICS = FALSE';

  -- Eleva dynamic statistics para tratar predicados e expressoes mais complexos.
  -- O nivel 4 melhora cardinalidade sem o custo agressivo dos niveis adaptativos altos.
  EXECUTE IMMEDIATE 'ALTER SESSION SET OPTIMIZER_DYNAMIC_SAMPLING = 4';

  -- Mantem os hints declarados no SQL disponiveis ao Cost-Based Optimizer.
  -- Preserva decisoes tecnicas explicitas usadas para queries criticas do pipeline.
  EXECUTE IMMEDIATE 'ALTER SESSION SET OPTIMIZER_IGNORE_HINTS = FALSE';

  -- Mantem hints de Parallel Execution disponiveis ao otimizador.
  -- Evita descartar PARALLEL, NO_PARALLEL e controles de distribuicao PX do SQL.
  EXECUTE IMMEDIATE 'ALTER SESSION SET OPTIMIZER_IGNORE_PARALLEL_HINTS = FALSE';

  -- Mantem neutro o custo relativo de acesso por indice contra full table scan.
  -- Evita favorecer indices artificialmente em um workload predominantemente analitico.
  EXECUTE IMMEDIATE 'ALTER SESSION SET OPTIMIZER_INDEX_COST_ADJ = 100';

  -- Nao presume blocos de indice previamente residentes no buffer cache.
  -- Evita favorecer nested loops e IN-list iterators sem evidencia operacional.
  EXECUTE IMMEDIATE 'ALTER SESSION SET OPTIMIZER_INDEX_CACHING = 0';

  -- Evita capturar automaticamente novos SQL Plan Baselines durante o pipeline.
  -- Reduz crescimento do SQL Management Base para SQLs dinamicos e temporarios.
  EXECUTE IMMEDIATE 'ALTER SESSION SET OPTIMIZER_CAPTURE_SQL_PLAN_BASELINES = FALSE';

  -- Utiliza SQL Plan Baselines existentes quando houver planos previamente aceitos.
  -- Reduz risco de regressao sem impedir que o CBO escolha entre baselines aprovados.
  EXECUTE IMMEDIATE 'ALTER SESSION SET OPTIMIZER_USE_SQL_PLAN_BASELINES = TRUE';

  -- Utiliza somente estatisticas publicadas durante a compilacao das consultas.
  -- Pending statistics ficam reservadas a sessoes especificas de teste e validacao.
  EXECUTE IMMEDIATE 'ALTER SESSION SET OPTIMIZER_USE_PENDING_STATISTICS = FALSE';

  -- Mantem Result Cache sob controle explicito de hints e anotacoes dos objetos.
  -- Evita inserir automaticamente consultas OLAP volumosas no cache de resultados.
  EXECUTE IMMEDIATE 'ALTER SESSION SET RESULT_CACHE_MODE = MANUAL';

  -- Impede cache de resultados dependentes de objetos remotos por tempo adicional.
  -- O valor zero evita respostas stale quando tabelas acessadas por DB link mudarem.
  EXECUTE IMMEDIATE 'ALTER SESSION SET RESULT_CACHE_REMOTE_EXPIRATION = 0';

  -- Exige texto SQL equivalente para compartilhamento normal de cursores.
  -- Preserva seletividade de literais, histogramas e Adaptive Cursor Sharing.
  EXECUTE IMMEDIATE 'ALTER SESSION SET CURSOR_SHARING = EXACT';

  -- Mantem agregacoes exatas e impede substituicao automatica por aproximacoes.
  -- Preserva a semantica numerica de features, metricas e validacoes do pipeline.
  EXECUTE IMMEDIATE 'ALTER SESSION SET APPROX_FOR_AGGREGATION = FALSE';

  -- Mantem COUNT DISTINCT exato em todas as consultas executadas pela sessao.
  -- Evita que cardinalidades de negocio sejam substituidas por estimativas.
  EXECUTE IMMEDIATE 'ALTER SESSION SET APPROX_FOR_COUNT_DISTINCT = FALSE';

  -- Mantem percentis exatos e elimina variacao decorrente de algoritmos aproximados.
  -- Preserva repetibilidade numerica quando os dados e a expressao forem equivalentes.
  EXECUTE IMMEDIATE 'ALTER SESSION SET APPROX_FOR_PERCENTILE = NONE';

  -- Mantem SQL Trace desabilitado durante o processamento produtivo.
  -- Evita overhead de tracing e geracao de arquivos; o parametro e deprecated no 19c.
  EXECUTE IMMEDIATE 'ALTER SESSION SET SQL_TRACE = FALSE';

  -- Mantem o DDL log adicional desabilitado durante a criacao de objetos temporarios.
  -- Evita escrita diagnostica adicional sem alterar a execucao normal dos DDLs.
  EXECUTE IMMEDIATE 'ALTER SESSION SET ENABLE_DDL_LOGGING = FALSE';

  -- Aguarda por DDL locks por ate 20 segundos antes de retornar erro.
  -- Reduz falhas transitorias em CREATE, DROP ou TRUNCATE concorrentes no pipeline.
  EXECUTE IMMEDIATE 'ALTER SESSION SET DDL_LOCK_TIMEOUT = 20';

  -- Padroniza conversoes implicitas de DATE usadas por SQL legado ou SQL dinamico.
  -- Binds DATE continuam preferiveis por evitar dependencia de formato textual.
  EXECUTE IMMEDIATE q'[ALTER SESSION SET NLS_DATE_FORMAT = 'YYYY-MM-DD HH24:MI:SS']';

  -- Padroniza ponto como separador decimal e virgula como separador de milhar.
  -- Reduz divergencias de parsing quando numeros forem representados como texto.
  EXECUTE IMMEDIATE q'[ALTER SESSION SET NLS_NUMERIC_CHARACTERS = '.,']';
END;
