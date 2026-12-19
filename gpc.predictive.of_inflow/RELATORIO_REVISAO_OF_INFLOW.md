# Relatório de revisão do fluxo gpc.predictive.of_inflow

Revisão do fluxo `gpc.predictive.of_inflow/_Main.R`, da configuração ao registro das
probabilidades no Oracle Database. A estrutura do pipeline foi mantida; as alterações
corrigem falhas de execução. O Technical Guide não foi alterado; as correções sugeridas
estão na última seção.

## Resultado

A execução simulada completou o fluxo inteiro: 76 targets do `tar_make()`, atribuição
dos identificadores, deploy no DuckDB nativo (`dk`) e deploy no Oracle. No Oracle
ficaram gravados o registro do modelo, 400 probabilidades de `OF_INFLOW_AUTHORISED`
(data de referência 2026-09, horizonte 3), a feature store de treino e de predição, as
44 lineages e os 13 artefatos, com os `BLOB` idênticos, em bytes, aos de `dk`.

## Ambiente de teste

| Item | Versão ou configuração |
| --- | --- |
| Oracle Database | Oracle AI Database 26ai Free (23.26.4), PDB `FREEPDB1`, In-Memory ativo |
| R | 4.6.1 |
| DuckDB | 2.0.1, extensões `quack`, `oracle` e `oraduck` |
| Servidores Quack | `dk` (banco nativo, porta 9494) e `im` (memória, porta 9696) |
| Dados | Sintéticos, 400 clientes, gerados para as tabelas de origem das lineages e do target |

Limitações do ambiente, sem efeito no código entregue:

- 2 CPUs: `CreateNestedCluster()` exige 3 (1 do chamador e 2 workers externos); no
  teste foi usada uma cópia local que não reserva a CPU do chamador;
- 8 GB de memória: `HPC_MAX_RAM` foi reduzido para 1500MB;
- o pacote `tibbleprint` não existe para o R 4.6.1 (aviso no `p_load`, sem erro).

## Falhas corrigidas

### Parte 1 (commit anterior desta branch)

| Arquivo | Falha | Correção |
| --- | --- | --- |
| `_Setup.R` | Nome do arquivo de conflitos divergente (`ResolveFunctionNameConflicts.R`) | Nome real `ResolveFunctionNameConflict.R` |
| `_targets.R` | Workers sem o pacote `duckdb` | `duckdb` em `packages` |
| `DuckdbBindParams.R` (novo) | Parâmetros preparados não funcionam em catálogos Quack | Valores como literais (`dbQuoteLiteral`), um comando por linha |
| Cerca de 20 funções (`Publish_ML_*`, `SetOption`, `GetOption` e outras) | `params =` em `dbExecute`/`dbGetQuery` | `DuckdbBindParams()` |
| `SetOptions.R` | Inserção vetorizada com parâmetros | Um `INSERT` por opção |
| `InsertModelArtifact.R` | `BLOB` por parâmetro | Data frame registrado localmente e `INSERT ... SELECT` |
| `DbBindVariables.R`, `DbDeclareBindVariable.R` | Expressão de bind incompatível com o template | Expressão `]' \|\| "var" \|\| q'[` |
| `DbExecuteTemplate.R` | Bloco PL/SQL devolve `TRUE`, não data frame | Retorno invisível do resultado |
| `Db.R` | `cli::make_style` removida | `cli::make_ansi_style` |
| `DbAudit.R` | Cursor da CTAS some do `v$sql` após consultas ao dicionário | Nós de cursor antes dos nós de tabela |
| `DbHints.R` | Colunas perdidas na consulta com hints | `vars = colnames(query)` |
| `DbPivotWider.R` | Bind variables não resolvidas na consulta de categorias | Literais a partir de `bindVariables` |
| `DbCastSQL.R`, `DbCastToDate.R` | `TO_DATE` sobre `DATE` gera ORA-01830 | `CAST(x AS DATE)` |
| `LoadPredictiveModelRunConfig.R` | Erro sem o yaml e sem a variável de ambiente | Retorno `NULL` invisível |
| `BuildPipelineHistoricalData.R`, `BuildPipelinePredictionData.R` | `!!!` de variável local no comando do target | `rlang::inject()` |
| `GenerateFeatureLineage_IM_ML_SEGMENTO_PGC_BDQ.R` | Pipe quebrado | Atribuição e pipe refeitos |
| Lineages `PORTABILIDADE_*`, `SLD_CONTA_CORR_POUP` | Colunas do pivot dependentes dos dados | `valores` fixos no `DbPivotWider()` |
| `GenerateFeatureLineage_IM_ML_CLIENTE.R` | `TO_DATE` sobre `DATE` | `CAST(... AS DATE)` |
| `ctas_create_table_inmemory_as_select.sql.template` | `READ ONLY` na CTAS particionada gera ORA-14466 | `ALTER TABLE ... READ ONLY` após a CTAS |
| `oracle_predictive_factory_create_tables_ML.sql` e `..._insert_ML_LIBRARY_ARTIFACT_12_14.sql` | Função local de PL/SQL chamada em SQL (PLS-00231) | Valor calculado em variável antes do comando |
| `DeployOracle.R` | Catálogo `ora_bulk` é somente leitura | `INSERT INTO ora.<TABELA> BY NAME` |

### Parte 2 (este commit)

| Arquivo | Falha | Correção |
| --- | --- | --- |
| `gpc.gerais/Funcoes/DuckdbConnection.R` | O cliente Quack carrega o catálogo no `ATTACH`; um worker não enxerga tabelas de `im` criadas depois por outro processo | `quack_clear_cache()` a cada reutilização da conexão |
| `ConsolidateHistoricalData.R` | Gravar em `im` lendo de `im` e do Oracle na mesma instrução não é suportado | União numa tabela temporária local e cópia para `im` |
| `TuneModelInitialGrid.R` | `LAMBDA` é palavra reservada no DuckDB 2.0 (erro de sintaxe) | `"LAMBDA"` entre aspas |
| `PublishPointblankAgent.R` | `col_vals_expr()` não aceita objeto `sql` e falha em tabelas de banco | Coluna `REGRA_CHECK` por precondição e `col_vals_equal()` |
| `Publish_ML_MODEL_ARTIFACT_LOG.R` | `autometric::log_read()` falha em arquivo de telemetria vazio | Arquivos vazios ignorados |
| `AssignIdentifiers_ML_IM.R` | O cliente Quack não expõe as sequences de `dk` | `nextval()` executado no servidor por `quack_query()` |
| `DeployDuckdb.R` | `DELETE` com subconsulta em outro catálogo e `INSERT` lendo de `dk`/`im` não são suportados | Cópias locais temporárias, `DELETE` com literais e `INSERT ... ANTI JOIN` local |
| `DeployOracle.R` | A extensão `oracle` limita cada valor a 65535 bytes; lineages e artefatos passam disso | Tabelas com `BLOB` gravadas pelo `ROracle` (`ConexaoDB()`) |
| `predictive_factory.lock` | Arquivo de lock incluído por engano no commit anterior | Removido |

## Decisões pendentes

1. **`DEFAULT nextval` nas tabelas de `dk`.** Em
   `duckdb_predictive_factory_create_tables_ML.sql`, as colunas
   `ID_ML_FEATURE_GENERATION` e `ID_ML_MODEL_REGISTRY` têm
   `DEFAULT nextval('dk.SEQ_...')`. O cliente Quack resolve esse default ao planejar
   um `INSERT` com dados locais e não encontra a sequence, o que impede o
   `DeployDuckdb()`. Os identificadores já são atribuídos explicitamente por
   `AssignIdentifiers_ML_IM()`. Recomendação: remover os dois `DEFAULT` do DDL (no
   teste, foram removidos com `ALTER TABLE ... ALTER COLUMN ... DROP DEFAULT`). O DDL
   não foi alterado no repositório.
1. **`CHECK` em `im`.** As tabelas de `dk` e do Oracle têm `CHECK` (por exemplo,
   `VegPerfilCliente` entre `'1001'` e `'2999'`) que as de `im` não têm. Um valor fora
   do domínio só é rejeitado no deploy, depois do treino. Recomendação: aplicar os mesmos
   `CHECK` em `im`, para a falha ocorrer na publicação da feature store.

## Itens a verificar no servidor

1. **Templates ausentes no repositório**: `query_exists_record`,
   `stats_gather_partition_data_referencia`, `ddl_seal_partitions_data_referencia`,
   `query_partition_range_interval` e `duckdb_query_cast`.
1. **`gpc.gerais` do repositório desatualizada em relação ao servidor**, em especial
   `DuckdbConnection()`, `DuckdbExecute()`, `DuckdbGetQuery()` e o
   `duckdb_client_startup.sql.template`. A correção do catálogo Quack precisa ser levada
   à versão do servidor.
1. **`DuckdbConnection()` do servidor**: `nzchar()` sobre `NULL` ou sobre um objeto de
   conexão falha; e, como a opção não é atualizada após a criação, uma nova conexão pode
   ser aberta a cada chamada.
1. **Nome do secret do `oraduck`**: o `gpc.ingestion` usa `CONNECTION 'ora_bulk'`, e o
   startup cria `ora_bulk_secret`.
1. **Qualificação de schema** em `ora.<TABELA>` com `PRIVILEGE_LEVEL 'all'`.
1. **Pacote `katex`** exigido pelo `pointblank` para o relatório HTML; precisa estar na
   biblioteca corporativa.
1. **Domínios dos dados de origem**: chaves únicas em `SUREG`, `HISTORICO_AGENCIA` e
   `TIPO_PERFIL_CLIENTE` (duplicidade multiplica linhas nas lineages) e `PERFIL_CLIENTE`
   entre 1001 e 2999.
1. **Colunas dependentes dos dados** nos pivots de `USO_DIGITAL` e `SHARE_WALLET`.
1. **`VegTotScore` como `NUMBER(2,2)`** e o tipo de `CLIENTE.DATA_NASC_FUND`.
1. **`OF_HIST_PRIMEIRO_CONSENT_INFLOW`** precisa existir na primeira execução.
1. **CPUs para o tuning**: `CreateNestedCluster()` exige pelo menos uma CPU para o
   chamador e uma por worker externo (`predy_tune_threads_outer`).
1. **`ShowStartupBanner()`** usa o objeto global `idModel`; fora do `RunPipeline()`
   (por exemplo, em `tar_workspace()`), a mensagem falha.
1. **Aviso do tidyselect** sobre vetor externo em `select()` em um dos targets.
1. **`DbPivotWider()`** ainda usa `for` (código anterior à revisão).

## Comportamento do Quack observado no DuckDB 2.0.1

| Operação | Resultado |
| --- | --- |
| Parâmetros preparados (`?`) em catálogo Quack | Não suportado |
| Tabela criada por outro processo após o `ATTACH` | Invisível até `quack_clear_cache()` |
| `INSERT`/`CTAS` em `im` lendo só de `im`, só do Oracle ou só de tabela local | Suportado |
| `INSERT`/`CTAS` em catálogo Quack lendo de Quack e de outra fonte | Não suportado |
| `DELETE` com subconsulta em outro catálogo | Não suportado |
| `nextval()` de sequence do servidor | Só por `quack_query()` |
| `DEFAULT nextval(...)` em `INSERT` com dados locais | Falha |
| Extensão `oracle`: valor `BLOB`/texto acima de 65535 bytes | Não suportado |

## Correções sugeridas para o Technical Guide

1. O Guide descreve o `DeployOracle()` pelo `ora_bulk`; o código usa o catálogo `ora` e,
   nas tabelas com `BLOB`, o `ROracle`.
1. O `DeployDuckdb()` é descrito como `INSERT ... SELECT` direto de `im`; o código usa
   cópias locais temporárias, por limitação do cliente Quack.
1. Os identificadores de `dk` vêm de `nextval()` executado no servidor por
   `quack_query()`.
1. Incluir as limitações do Quack listadas acima na seção de arquitetura do DuckDB.
1. Registrar a dependência do pacote `katex` para os relatórios do `pointblank`.
