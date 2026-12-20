# Pendências

Ajustes decididos pelo responsável pelo projeto e o que ainda depende de decisão.
Atualizado em 03/12/2026.

## Aplicado

- **Catálogos de `DuckdbConnection()`:** `ora` (extensão `oracle`), `ora_bulk`
  (extensão `oraduck`), `dk` e `im` como clientes do Quack (`QUACK_SERVER_ADDRESS_DK`,
  porta 9494, e `QUACK_SERVER_ADDRESS_IM`, porta 9496; token em `QUACK_SERVER_TOKEN`).
  Prefixos aplicados no código e no guia; o catálogo `arrow` foi descartado, pois o Arrow
  troca dados com o R sem `ATTACH`.
- **Execução exclusiva:** `RunPipeline()` cria `predictive_factory.lock` na pasta
  `gpc.predictive.factory` e o remove ao final; uma segunda learning task é interrompida
  enquanto o arquivo existir.
- **Data de referência:** `RunPipeline()` leva `dataReferencia` ao primeiro dia do mês
  (`lubridate::floor_date()`) antes de qualquer consulta.
- **Fluxo das tabelas `ML_*`:** sem cópia de histórico do Oracle para o DuckDB.
  `InitializeTables_ML()` foi substituída por `CreateMemoryTables()`, que executa
  `Sources/duckdb_predictive_factory_create_tables_dk_im.sql` e cria cada `im.ML_*` a
  partir de `dk.ML_*` (`WHERE 0 = 1`).
- **DDL:** `Sources/oracle_predictive_factory_create_tables_ML.sql` (Oracle 19.32 EE) e
  `Sources/duckdb_predictive_factory_create_tables_ML.sql` (DuckDB 2.0.1), em script
  único cada; os arquivos por tabela e os templates `ddl_duckdb_*` foram removidos.
- **Tuning:** a grade inicial herdada do mês anterior não leva mais os escores; os
  candidatos são reavaliados nos folds do mês corrente.
- **`_Setup.R`:** vírgula ausente em `assign()` corrigida; chamada a
  `LoadPredictiveModelRunConfig()`; mensagem de erro da carga de funções restaurada.
- **DDL Oracle:** `PREDICTION_CLASS` e `PREDICTION_DETAILS` com `BYTE`.
- **Deploy:** `AssignIdentifiers_ML_IM()` grava em `im` os identificadores definitivos;
  `DeployDuckdb()` (`im` → `dk`) e `DeployOracle()` (`im` → `ora_bulk`) copiam a partir
  de `im`, após o `tar_make()`; `ConsolidateTables_ML()` e `Deploy_ORACLE()` foram
  removidas.
- **Lock:** `CreatePipelineLock()`, usada por `RunPipeline()` e `DeleteModelRun()`.
- **Scripts DDL:** em `gpc.predictive.factory/Sources/`.
- **`_Setup.R`:** sem a chamada a `tidyverse::tidyverse_packages()` e sem a linha
  comentada de `DuckdbConnection()`.
- **Opções:** o pacote `options` e `DefineOptions()` foram substituídos por
  `Sources/options.yaml`, carregado por `SetOptions()` na tabela `im.ML_LIBRARY_OPTION`
  (`OPTION_KEY`, `OPTION_VALUE` JSON, `OPTION_DESCRIPTION`) e lido por `GetOption()`;
  `SetOption()` altera uma opção durante a execução. O capítulo de opções do guia é
  gerado do YAML por `scripts/opcoes.R`.
- **Revisão do guia (02/12):** botão para expandir o conteúdo e para baixar o PDF;
  página Autores e autores na capa; capítulo Como executar; datas nas 86 referências que
  saíam como [S.d.]; playground de gradient boosting refeito (adaptado de Rogozhnikov,
  2016); guia de uso sob cada componente interativo; diagramas Mermaid das páginas de
  funções corrigidos; divisão da amostra em diagrama hierárquico; referência das funções
  em parte própria, sem numeração de capítulo.
- **Independência de linguagem:** requisito e linha do tempo das linguagens no capítulo
  de arquitetura.
- **PDF:** tabelas em corpo menor, com quebra de linha permitida também na primeira
  palavra de cada célula.
- **Revisão (03/12):** tipos refinados no DuckDB (`BOOLEAN`, inteiros sem sinal e
  `ENUM`, que identifica as features do one-hot encoding); `VeqFreqMensalAcumulada*`
  como `Integer(3)`, `QtdInstituicoes*` com `NUMBER(4)` e `VeqQtdTransacoesMensaisUnica`
  com `NUMBER(6)` no Oracle; `Vf4Sureg` passa a ser o nome da superintendência
  (`SUREG.NOME_SUREG`, com `_` no lugar dos espaços), sem a FK para `SUREG`;
  `DefineValidCustomers()` mantém clientes com `DATA_OBITO` nula; opções sem uso
  removidas (`max_trees`, `stop_iter` e `predy_columns_key_context`).
- **Identidade visual (03/12):** cores da marca do cliente nos temas e nos links,
  `ENUM` de `Vf4Sureg` com os nomes da `SUREG`, `VegPerfilCliente` como `VARCHAR2(4)`,
  diagramas do `flow` nas páginas de funções, estágio *homologado*, apêndice de
  licenças e epígrafe na edição original de 1588.
- **Auditoria do of_inflow (20/12, PRs 37 a 42):** target sem o cliente que consentiu
  antes de `dataTargetStart`; ambiente sem `ps_environ()`; bind variables reais na carga
  In-Memory (`EXECUTE IMMEDIATE ... USING`) e tag fixa `/* PF_LINEAGE: ... */`;
  `TRUNCATE` quando a estrutura da tabela é igual e `bindVariablesLiteral`; feature store
  interrompida com lineage vazia; nós de cursor da auditoria guardados no bloco da carga
  (`PF_AUDIT_SNAPSHOT`); `PREDICTION_VALUE` sem calibração; macros
  `VW_ML_FEATURE_LINEAGE`, `VW_ML_MODEL_PREDICTION` e `VW_ML_MODEL_ARTIFACT_*` e funções de conferência `DbQuery_*` e
  `DbExtract_ML_MODEL_ARTIFACT*` em `gpc.gerais`.

## Em aberto

- **`_Setup.R`:** caminho truncado na cópia recebida
  (`gpc.gerais/Sources/ResolveFunctionNameConfl...`); o nome completo do arquivo não
  está no repositório.
- **`BayesianOptimization()`:** não há função própria com esse nome; é a função do pacote
  `rBayesianOptimization`, chamada por `TuneModel()`, e o pacote segue em `_targets.R`.
- **`RenderRoxygenToQuarto()`:** reescrita sem `for` e sem funções aninhadas; como não é
  chamada pelo pipeline, passou para `Sources/`.
- **Pacote `options`:** ainda usado em `gpc.gerais` (`GetConfig()`, `DuckdbConnection()`)
  e carregado em `_Setup.R` e `_targets.R`; a Predictive Factory não depende mais dele.
- **`IND_OBITO`:** criar em `CLIENTE` a coluna virtual `IND_OBITO` (`'S'` ou `'N'`),
  derivada de `DATA_OBITO`, para simplificar o filtro de clientes vivos.

