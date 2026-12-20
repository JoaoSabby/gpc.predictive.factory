/*
#' @title Criação das tabelas ML_* da Predictive Factory no DuckDB
#'
#' @description
#' Cria, no banco nativo do DuckDB 2.0.1 (catálogo `dk`), as sequences, as nove tabelas
#' `ML_*` e a view do histórico de tuning, espelho das tabelas do Oracle Database criadas
#' por `oracle_predictive_factory_create_tables_ML.sql`.
#'
#' @details
#' É executado uma única vez, com o catálogo `dk` anexado. As tabelas seguem a ordem das
#' chaves estrangeiras. Os tipos do Oracle são convertidos assim: `NUMBER(p)` para
#' `INTEGER` ou `BIGINT`, `NUMBER(p,s)` para `DECIMAL(p,s)`, `VARCHAR2` e `CLOB` para
#' `VARCHAR`, `DATE` para `DATE` e `BLOB` para `BLOB`.
#'
#' O Oracle não tem tipos lógico, sem sinal nem de lista de valores; por isso, guarda
#' esses domínios como `NUMBER` ou `VARCHAR2` com uma restrição `CHECK`. No DuckDB, o tipo
#' é refinado pelo tipo da coluna na lineage e pela regra da store:
#'
#' | Regra no Oracle | Tipo no DuckDB | Exemplo |
#' |:---|:---|:---|
#' | `NUMBER(1)` com `CHECK (x IN (0, 1))` | `BOOLEAN` | `VeqTemCartaoCredito` |
#' | lista de textos, ou código de texto na lineage com lista ou faixa definida | `ENUM` | `Sexo`, `SegmentoComercial`, `NivelEscolaridade` |
#' | inteiro com `CHECK (x >= 0)` ou faixa não negativa | `UTINYINT` (até 255), `USMALLINT` (até 65.535) ou `UINTEGER` | `Idade`, `TempoCoorte` |
#'
#' O tamanho do inteiro sem sinal segue o maior entre o número de dígitos da lineage e a
#' precisão do Oracle. A restrição que o tipo já garante não é repetida (`IN (0, 1)`,
#' a lista do `ENUM` e `>= 0`); as demais são mantidas, como a faixa de `Idade` e o
#' formato de `VegPerfilCliente`. O `ENUM` é declarado na própria coluna, e não por `CREATE TYPE`,
#' para que as tabelas de `im`, criadas a partir de `dk`, herdem o tipo. As chaves
#' (`SEQUENCIA_CLIENTE` e os identificadores `ID_*`) mantêm `INTEGER`, como nas junções
#' com o Oracle. As funções que trocam dados com o Oracle fazem a conversão:
#' `Publish_ML_FEATURE_STORE()` na carga e `DeployOracle()` na cópia de volta.
#'
#' O `ENUM` marca as features categóricas: na seleção de features, cada categoria de uma
#' coluna `ENUM` ou `VARCHAR` gera uma indicadora (one-hot encoding). Os valores do `ENUM`
#' de `Vf4Sureg` são os nomes da tabela `SUREG` (`NOME_SUREG`); `VegPerfilCliente` é um
#' código de quatro dígitos guardado como texto (`VARCHAR`), como na lineage.
#'
#' As restrições declaradas por `ALTER TABLE` no Oracle entram no próprio `CREATE TABLE`,
#' pois o DuckDB não aceita a inclusão posterior; `TRUNC(x, 'MM')` vira
#' `date_trunc('month', x)`, `REGEXP_LIKE` vira `regexp_matches` e `IS JSON` vira
#' `json_valid(decode(x))`. As chaves estrangeiras para tabelas fora do prefixo `ML_` não
#' são criadas, pois essas tabelas não existem no DuckDB.
#'
#' As tabelas de biblioteca (`ML_LIBRARY_METHOD` e `ML_LIBRARY_ARTIFACT`) recebem, ao
#' final, os registros carregados no Oracle pelo seu script de criação; por isso, o
#' script é executado em uma conexão aberta por `DuckdbConnection()`, com o catálogo `ora`
#' anexado. As demais tabelas nascem vazias.
#'
#' As sequences dos identificadores de `ML_FEATURE_GENERATION` e `ML_MODEL_REGISTRY`
#' começam em 1, pois as tabelas nascem vazias no Oracle e no DuckDB.
#'
#' @references
#' DuckDB. CREATE TABLE Statement.
#' https://duckdb.org/docs/sql/statements/create_table
#'
#' DuckDB. Constraints.
#' https://duckdb.org/docs/sql/constraints
#'
#' @md
#'
#' @author
#' {{< include /docs/authors.qmd >}}
*/

-- ======================================================================================
-- ML_LIBRARY_METHOD
-- ======================================================================================
-- Tabela espelho do Oracle
CREATE TABLE IF NOT EXISTS dk.ML_LIBRARY_METHOD (
  ID_ML_LIBRARY_METHOD                     INTEGER        NOT NULL,
  METHOD_NAME                              VARCHAR        NOT NULL,
  METHOD_LITERATURE                        VARCHAR        NOT NULL,
  METHOD_STAGE                             ENUM('EXTENSIBLE', 'BACKLOG', 'RESEARCH', 'DEVELOPMENT', 'BUILT_IN', 'DEPRECATED', 'RETIRED') NOT NULL,
  METHOD_DESCRIPTION                       VARCHAR        NOT NULL,
  CONSTRAINT PK_ML_LIBRARY_METHOD PRIMARY KEY (ID_ML_LIBRARY_METHOD),
  CONSTRAINT UK_ML_LIBRARY_METHOD_NAME UNIQUE (METHOD_NAME)
);

-- ======================================================================================
-- ML_LIBRARY_ARTIFACT
-- ======================================================================================
-- Tabela espelho do Oracle
CREATE TABLE IF NOT EXISTS dk.ML_LIBRARY_ARTIFACT (
  ID_ML_LIBRARY_ARTIFACT                   INTEGER        NOT NULL,
  ARTIFACT_OBJECT                          VARCHAR        NOT NULL,
  ARTIFACT_DOMAIN                          ENUM('DATA', 'FEATURE', 'MODEL', 'EXPLAIN', 'AUDIT', 'DECISION') NOT NULL,
  ARTIFACT_FORMAT                          ENUM('BINARY', 'HTML', 'JPEG', 'JSON', 'LATEX', 'MARKDOWN', 'ONNX', 'PARQUET', 'PDF', 'PNG', 'QS2', 'RDS', 'SQL', 'TEXT', 'TOML', 'YAML', 'ZIP') NOT NULL,
  ARTIFACT_TYPE                            ENUM('ARCHIVE', 'MATRIX', 'MODEL', 'MAPPING', 'TABLE', 'REPORT', 'SCRIPT', 'SCHEMA', 'GRAPH', 'DOCUMENT', 'LOG') NOT NULL,
  ARTIFACT_STORAGE                         ENUM('TEXT', 'JSON', 'RAW', 'RAW_COMPRESS') NOT NULL,
  ARTIFACT_CONTRACT                        BLOB           NOT NULL,
  CONSTRAINT PK_ML_LIBRARY_ARTIFACT PRIMARY KEY (ID_ML_LIBRARY_ARTIFACT),
  CONSTRAINT UK_ML_LIBRARY_ARTIFACT_OBJECT UNIQUE (ARTIFACT_OBJECT),
  CONSTRAINT CK_ML_LIBRARY_ARTIFACT_OBJECT CHECK ( regexp_matches(ARTIFACT_OBJECT, '^[A-Z][A-Z0-9]*(_[A-Z0-9]+)*$') ),
  CONSTRAINT CK_ML_LIBRARY_ARTIFACT_CONTRACT CHECK ( json_valid(decode(ARTIFACT_CONTRACT)) )
);

-- ======================================================================================
-- ML_FEATURE_GENERATION
-- ======================================================================================
-- Sequence do identificador, iniciada em 1
CREATE SEQUENCE IF NOT EXISTS dk.SEQ_ML_FEATURE_GENERATION START 1;

-- Tabela espelho do Oracle
CREATE TABLE IF NOT EXISTS dk.ML_FEATURE_GENERATION (
  ID_ML_FEATURE_GENERATION                 INTEGER        DEFAULT nextval('dk.SEQ_ML_FEATURE_GENERATION') NOT NULL,
  DATA_REFERENCIA                          DATE           NOT NULL,
  LANDMARK_WINDOW                          UTINYINT       NOT NULL,
  SUMMARY_WINDOW                           INTEGER        NOT NULL,
  LINEAGE_CONTRACT                         BLOB           ,
  CONSTRAINT PK_ML_FEATURE_GENERATION PRIMARY KEY (ID_ML_FEATURE_GENERATION),
  CONSTRAINT CK_ML_FEATURE_GENERATION_DATA_REFERENCIA CHECK ( DATA_REFERENCIA = date_trunc('month', DATA_REFERENCIA)::DATE ),
  CONSTRAINT CK_ML_FEATURE_GENERATION_LANDMARK_WINDOW CHECK ( LANDMARK_WINDOW BETWEEN 1 AND 120 ),
  CONSTRAINT CK_ML_FEATURE_GENERATION_WINDOWS CHECK ( SUMMARY_WINDOW <= LANDMARK_WINDOW ),
  CONSTRAINT CK_ML_FEATURE_GENERATION_LINEAGE_CONTRACT CHECK ( json_valid(decode(LINEAGE_CONTRACT)) )
);

-- ======================================================================================
-- ML_FEATURE_LINEAGE
-- ======================================================================================
-- Tabela espelho do Oracle
CREATE TABLE IF NOT EXISTS dk.ML_FEATURE_LINEAGE (
  ID_ML_FEATURE_GENERATION                 INTEGER        NOT NULL,
  LINEAGE_NAME                             VARCHAR        NOT NULL,
  DATA_REFERENCIA                          DATE           NOT NULL,
  LINEAGE_CONTRACT                         BLOB           NOT NULL,
  LINEAGE_CONTENT                          BLOB           NOT NULL,
  LINEAGE_QUERY                            VARCHAR        NOT NULL,
  CONSTRAINT PK_ML_FEATURE_LINEAGE PRIMARY KEY ( ID_ML_FEATURE_GENERATION, LINEAGE_NAME ),
  CONSTRAINT FK_ML_FEATURE_LINEAGE_ID_ML_FEATURE_GENERATION FOREIGN KEY (ID_ML_FEATURE_GENERATION) REFERENCES dk.ML_FEATURE_GENERATION (ID_ML_FEATURE_GENERATION),
  CONSTRAINT CK_ML_FEATURE_LINEAGE_NAME CHECK ( regexp_matches(LINEAGE_NAME, '^[a-zA-Z][a-zA-Z0-9_\.]*([_][a-zA-Z0-9_\.]+)*$') ),
  CONSTRAINT CK_ML_FEATURE_LINEAGE_CONTRACT CHECK ( json_valid(decode(LINEAGE_CONTRACT)) ),
  CONSTRAINT CK_ML_FEATURE_LINEAGE_CONTENT CHECK ( json_valid(decode(LINEAGE_CONTENT)) )
);

-- ======================================================================================
-- ML_FEATURE_STORE
-- ======================================================================================
-- Tabela espelho do Oracle
CREATE TABLE IF NOT EXISTS dk.ML_FEATURE_STORE (
  ID_ML_FEATURE_GENERATION                 INTEGER        NOT NULL,
  DATA_REFERENCIA                          DATE           NOT NULL,
  SEQUENCIA_CLIENTE                        INTEGER        NOT NULL,
  "AgenciaDigital"                         BOOLEAN        ,
  "CicloVida"                              UTINYINT       ,
  "CreditoTomadoBanrisul"                  DECIMAL(16,2)  ,
  "CreditoTomadoSFN"                       DECIMAL(16,2)  ,
  "EstadoCivil"                            ENUM('1', '2', '3', '4', '5', '6', '7') ,
  "Idade"                                  UTINYINT       ,
  "MaturidadeDigital"                      ENUM('1', '2', '3', '4') ,
  "Montante_BAN"                           DECIMAL(16,2)  ,
  "Montante_BAN_CARTAO"                    DECIMAL(16,2)  ,
  "Montante_BAN_CHEQUE_ESPECIAL"           DECIMAL(16,2)  ,
  "Montante_BAN_EMPRESTIMO"                DECIMAL(16,2)  ,
  "Montante_BAN_FINANCIAMENTO"             DECIMAL(16,2)  ,
  "Montante_BAN_IMOBILIARIO"               DECIMAL(16,2)  ,
  "Montante_BAN_LIMITE"                    DECIMAL(16,2)  ,
  "Montante_BAN_OUTROS"                    DECIMAL(16,2)  ,
  "Montante_SFN"                           DECIMAL(16,2)  ,
  "Montante_SFN_CARTAO"                    DECIMAL(16,2)  ,
  "Montante_SFN_CHEQUE_ESPECIAL"           DECIMAL(16,2)  ,
  "Montante_SFN_EMPRESTIMO"                DECIMAL(16,2)  ,
  "Montante_SFN_FINANCIAMENTO"             DECIMAL(16,2)  ,
  "Montante_SFN_IMOBILIARIO"               DECIMAL(16,2)  ,
  "Montante_SFN_LIMITE"                    DECIMAL(16,2)  ,
  "Montante_SFN_OUTROS"                    DECIMAL(16,2)  ,
  "NivelEscolaridade"                      ENUM('1', '2', '3', '4', '5', '6', '7', '8', '9', '10', '11', '12', '13', '14', '15', '16', '17', '18', '19', '20', '21', '22', '23', '24', '25', '26', '27', '28', '29') ,
  "QtdInstituicoesOUTRAS"                  USMALLINT      ,
  "QtdInstituicoesSFN"                     USMALLINT      ,
  "QtdOperacoesSFN"                        USMALLINT      ,
  "RazaoCreditoTomado"                     DECIMAL(7,6)   ,
  "Segmento"                               ENUM('AFI_Tomador_Superior', 'AFI_Tomador', 'AFI_Ambos', 'AFI_Investidor', 'AFI_Neutro', 'PER_Tomador_Superior', 'PER_Tomador', 'PER_Ambos', 'PER_Investidor', 'PER_Neutro', 'VAR_Tomador_Superior', 'VAR_Tomador', 'VAR_Ambos', 'VAR_Investidor', 'VAR_Neutro') ,
  "SegmentoComercial"                      ENUM('51', '53', '54') ,
  "Sexo"                                   ENUM('F', 'M') ,
  "ShareOfWallet_CARTAO"                   DECIMAL(7,6)   ,
  "ShareOfWallet_CHEQUE_ESPECIAL"          DECIMAL(7,6)   ,
  "ShareOfWallet_EMPRESTIMO"               DECIMAL(7,6)   ,
  "ShareOfWallet_FINANCIAMENTO"            DECIMAL(7,6)   ,
  "ShareOfWallet_GERAL"                    DECIMAL(7,6)   ,
  "ShareOfWallet_IMOBILIARIO"              DECIMAL(7,6)   ,
  "ShareOfWallet_LIMITE"                   DECIMAL(7,6)   ,
  "ShareOfWallet_OUTROS"                   DECIMAL(7,6)   ,
  "TempoCoorte"                            USMALLINT      ,
  "TipoCliente"                            ENUM('GC', 'ON', 'PL', 'OU') ,
  "Ve2FunciBanrisul"                       BOOLEAN        ,
  "Ve6ValorFolhaPgto"                      DECIMAL(16,2)  ,
  "Ve6ValorRendimento"                     DECIMAL(16,2)  ,
  "VegClassificacaoRisco"                  ENUM('1', '2', '3', '4', '5', '6', '7', '8', '9', '10', '11', '12', '99') ,
  "VegFuncPublico"                         BOOLEAN        ,
  "VegLimiteCalculado"                     DECIMAL(16,2)  ,
  "VegLimiteCartao"                        DECIMAL(16,2)  ,
  "VegLimiteFinal"                         DECIMAL(16,2)  ,
  "VegLimiteMaximo"                        DECIMAL(16,2)  ,
  "VegPerfilCliente"                       VARCHAR        ,
  "VegTemCredito"                          BOOLEAN        ,
  "VegTotScore"                            DECIMAL(2,2)   ,
  "VeiIndFolhaBcoAtu"                      BOOLEAN        ,
  "VekCreditoTomadoBanrisul_Ori"           DECIMAL(16,2)  ,
  "VekPossuiCreditoLiquidacao"             BOOLEAN        ,
  "VelCreditoTomadoSFN_Ori"                DECIMAL(16,2)  ,
  "VepLimiteConta"                         DECIMAL(16,2)  ,
  "VeqCaptacaoIncidencia"                  BOOLEAN        ,
  "VeqCaptacaoQtdReducao"                  UTINYINT       ,
  "VeqCaptacaoRecencia"                    UTINYINT       ,
  "VeqCaptacaoSaldo"                       DECIMAL(16,2)  ,
  "VeqCreditoIncidencia"                   BOOLEAN        ,
  "VeqCreditoQtdReducao"                   UTINYINT       ,
  "VeqCreditoRecencia"                     UTINYINT       ,
  "VeqCreditoSaldo"                        DECIMAL(16,2)  ,
  "VeqDebitoAutomatico"                    BOOLEAN        ,
  "VeqFreqMensalAcumulada"                 USMALLINT      ,
  "VeqFreqMensalAcumuladaCaptacao"         USMALLINT      ,
  "VeqFreqMensalAcumuladaCaptacaoRelativa" DECIMAL(7,6)   ,
  "VeqFreqMensalAcumuladaCompraUso"        USMALLINT      ,
  "VeqFreqMensalAcumuladaCompraUsoRelativa" DECIMAL(7,6)   ,
  "VeqFreqMensalAcumuladaCredito"          USMALLINT      ,
  "VeqFreqMensalAcumuladaCreditoRelativa"  DECIMAL(7,6)   ,
  "VeqFreqMensalAcumuladaRelativa"         DECIMAL(7,6)   ,
  "VeqIncidenciaCompra"                    BOOLEAN        ,
  "VeqPossuiComposicaoDivida"              BOOLEAN        ,
  "VeqQtdTransacoesMensaisUnica"           UINTEGER       ,
  "VeqRecenciaCompra"                      UTINYINT       ,
  "VeqSaldoVeqSaldoContaCorrente"          DECIMAL(16,2)  ,
  "VeqSaldoVeqSaldoPoupanca"               DECIMAL(16,2)  ,
  "VeqTemCartaoCredito"                    BOOLEAN        ,
  "VeqUsaCartaoCredito"                    BOOLEAN        ,
  "VeqVolumeTransacoesMensaisTotal"        DECIMAL(16,2)  ,
  "VerQtdProdutos"                         UTINYINT       ,
  "VerSdMensalVlrMc"                       DECIMAL(16,2)  ,
  "VerTotalMensalVlrEfetivo"               DECIMAL(16,2)  ,
  "VerTotalMensalVlrMc"                    DECIMAL(16,2)  ,
  "VewQtdDebitoAutomatico"                 UTINYINT       ,
  "Vf4Categoria"                           ENUM('A', 'B', 'C', 'D', 'E', 'F') ,
  "Vf4Sureg"                               ENUM('NAO_IDENTIFICADA', 'DIRECAO_GERAL', 'SUREG_SUL', 'SUREG_SERRA', 'SUREG_CENTRO', 'SUREG_FRONTEIRA', 'SUREG_NOROESTE', 'SUREG_ALTO_URUGUAI', 'SUREG_LESTE', 'SUREG_GESTAO_DG', 'SUREG_PORTO_ALEGRE', 'SUREG_OUTROS_ESTADOS', 'AGENCIA_DIGITAL', 'SUREG_POA_CENTRO_SUL', 'COM_CORPORATIVO', 'SUREG_SEDE') ,
  "VfpIncidenciaCompraUso"                 BOOLEAN        ,
  "VfpQtdDigitalConsulta"                  USMALLINT      ,
  "VfpQtdDigitalFinanceiro"                USMALLINT      ,
  "VfpRecenciaCompraUso"                   UTINYINT       ,
  "Vh4PossuiPortabilidadeSalarioSaida"     BOOLEAN        ,
  "Vh4TipoPortabilidadeSalario_E"          BOOLEAN        ,
  "Vh4TipoPortabilidadeSalario_ES"         BOOLEAN        ,
  "Vh4TipoPortabilidadeSalario_S"          BOOLEAN        ,
  "Vh4ValorLiquidoPortabilidadeSalarioSaida" DECIMAL(16,2)  ,
  "Vh4ValorPortabilidadeSalarioEntrada"    DECIMAL(16,2)  ,
  "Vh4ValorPortabilidadeSalarioSaida"      DECIMAL(16,2)  ,
  "Vh5PossuiPortabilidadeCreditoSaida"     BOOLEAN        ,
  "Vh5TipoPortabilidadeCredito_E"          BOOLEAN        ,
  "Vh5TipoPortabilidadeCredito_ES"         BOOLEAN        ,
  "Vh5TipoPortabilidadeCredito_S"          BOOLEAN        ,
  "Vh5ValorLiquidoPortabilidadeCreditoSaida" DECIMAL(16,2)  ,
  "Vh5ValorPortabilidadeCreditoEntrada"    DECIMAL(16,2)  ,
  "Vh5ValorPortabilidadeCreditoSaida"      DECIMAL(16,2)  ,
  CONSTRAINT CK_ML_FEATURE_STORE_DATA_REFERENCIA CHECK ( "DATA_REFERENCIA" = date_trunc('month', "DATA_REFERENCIA")::DATE ),
  CONSTRAINT CK_ML_FEATURE_STORE_SEQUENCIA_CLIENTE CHECK ( "SEQUENCIA_CLIENTE" > 0 ),
  CONSTRAINT CK_ML_FEATURE_STORE_IDADE CHECK ( "Idade" BETWEEN 0 AND 140 ),
  CONSTRAINT CK_ML_FEATURE_STORE_VEGPERFILCLIENTE CHECK ( LENGTH("VegPerfilCliente") = 4 AND "VegPerfilCliente" BETWEEN '1001' AND '2999' ),
  CONSTRAINT CK_ML_FEATURE_STORE_CREDITOTOMADOBANRISUL CHECK ( "CreditoTomadoBanrisul" >= 0 ),
  CONSTRAINT CK_ML_FEATURE_STORE_CREDITOTOMADOSFN CHECK ( "CreditoTomadoSFN" >= 0 ),
  CONSTRAINT CK_ML_FEATURE_STORE_MONTANTE_BAN CHECK ( "Montante_BAN" >= 0 ),
  CONSTRAINT CK_ML_FEATURE_STORE_MONTANTE_BAN_CARTAO CHECK ( "Montante_BAN_CARTAO" >= 0 ),
  CONSTRAINT CK_ML_FEATURE_STORE_MONTANTE_BAN_CHEQUE_ESPECIAL CHECK ( "Montante_BAN_CHEQUE_ESPECIAL" >= 0 ),
  CONSTRAINT CK_ML_FEATURE_STORE_MONTANTE_BAN_EMPRESTIMO CHECK ( "Montante_BAN_EMPRESTIMO" >= 0 ),
  CONSTRAINT CK_ML_FEATURE_STORE_MONTANTE_BAN_FINANCIAMENTO CHECK ( "Montante_BAN_FINANCIAMENTO" >= 0 ),
  CONSTRAINT CK_ML_FEATURE_STORE_MONTANTE_BAN_IMOBILIARIO CHECK ( "Montante_BAN_IMOBILIARIO" >= 0 ),
  CONSTRAINT CK_ML_FEATURE_STORE_MONTANTE_BAN_LIMITE CHECK ( "Montante_BAN_LIMITE" >= 0 ),
  CONSTRAINT CK_ML_FEATURE_STORE_MONTANTE_BAN_OUTROS CHECK ( "Montante_BAN_OUTROS" >= 0 ),
  CONSTRAINT CK_ML_FEATURE_STORE_MONTANTE_SFN CHECK ( "Montante_SFN" >= 0 ),
  CONSTRAINT CK_ML_FEATURE_STORE_MONTANTE_SFN_CARTAO CHECK ( "Montante_SFN_CARTAO" >= 0 ),
  CONSTRAINT CK_ML_FEATURE_STORE_MONTANTE_SFN_CHEQUE_ESPECIAL CHECK ( "Montante_SFN_CHEQUE_ESPECIAL" >= 0 ),
  CONSTRAINT CK_ML_FEATURE_STORE_MONTANTE_SFN_EMPRESTIMO CHECK ( "Montante_SFN_EMPRESTIMO" >= 0 ),
  CONSTRAINT CK_ML_FEATURE_STORE_MONTANTE_SFN_FINANCIAMENTO CHECK ( "Montante_SFN_FINANCIAMENTO" >= 0 ),
  CONSTRAINT CK_ML_FEATURE_STORE_MONTANTE_SFN_IMOBILIARIO CHECK ( "Montante_SFN_IMOBILIARIO" >= 0 ),
  CONSTRAINT CK_ML_FEATURE_STORE_MONTANTE_SFN_LIMITE CHECK ( "Montante_SFN_LIMITE" >= 0 ),
  CONSTRAINT CK_ML_FEATURE_STORE_MONTANTE_SFN_OUTROS CHECK ( "Montante_SFN_OUTROS" >= 0 ),
  CONSTRAINT CK_ML_FEATURE_STORE_VE6VALORFOLHAPGTO CHECK ( "Ve6ValorFolhaPgto" >= 0 ),
  CONSTRAINT CK_ML_FEATURE_STORE_VEGLIMITECALCULADO CHECK ( "VegLimiteCalculado" >= 0 ),
  CONSTRAINT CK_ML_FEATURE_STORE_VEGLIMITECARTAO CHECK ( "VegLimiteCartao" >= 0 ),
  CONSTRAINT CK_ML_FEATURE_STORE_VEGLIMITEFINAL CHECK ( "VegLimiteFinal" >= 0 ),
  CONSTRAINT CK_ML_FEATURE_STORE_VEGLIMITEMAXIMO CHECK ( "VegLimiteMaximo" >= 0 ),
  CONSTRAINT CK_ML_FEATURE_STORE_VEKCREDITOTOMADOBANRISUL_ORI CHECK ( "VekCreditoTomadoBanrisul_Ori" >= 0 ),
  CONSTRAINT CK_ML_FEATURE_STORE_VELCREDITOTOMADOSFN_ORI CHECK ( "VelCreditoTomadoSFN_Ori" >= 0 ),
  CONSTRAINT CK_ML_FEATURE_STORE_VEPLIMITECONTA CHECK ( "VepLimiteConta" >= 0 ),
  CONSTRAINT CK_ML_FEATURE_STORE_VEQCAPTACAOSALDO CHECK ( "VeqCaptacaoSaldo" >= 0 ),
  CONSTRAINT CK_ML_FEATURE_STORE_VEQCREDITOSALDO CHECK ( "VeqCreditoSaldo" >= 0 ),
  CONSTRAINT CK_ML_FEATURE_STORE_VEQSALDOVEQSALDOCONTACORRENTE CHECK ( "VeqSaldoVeqSaldoContaCorrente" >= 0 ),
  CONSTRAINT CK_ML_FEATURE_STORE_VEQSALDOVEQSALDOPOUPANCA CHECK ( "VeqSaldoVeqSaldoPoupanca" >= 0 ),
  CONSTRAINT CK_ML_FEATURE_STORE_VERSDMENSALVLRMC CHECK ( "VerSdMensalVlrMc" >= 0 ),
  CONSTRAINT CK_ML_FEATURE_STORE_VERTOTALMENSALVLREFETIVO CHECK ( "VerTotalMensalVlrEfetivo" >= 0 ),
  CONSTRAINT CK_ML_FEATURE_STORE_VH4VALORPORTABILIDADESALARIOENTRADA CHECK ( "Vh4ValorPortabilidadeSalarioEntrada" >= 0 ),
  CONSTRAINT CK_ML_FEATURE_STORE_VH4VALORPORTABILIDADESALARIOSAIDA CHECK ( "Vh4ValorPortabilidadeSalarioSaida" >= 0 ),
  CONSTRAINT CK_ML_FEATURE_STORE_VH5VALORPORTABILIDADECREDITOENTRADA CHECK ( "Vh5ValorPortabilidadeCreditoEntrada" >= 0 ),
  CONSTRAINT CK_ML_FEATURE_STORE_VH5VALORPORTABILIDADECREDITOSAIDA CHECK ( "Vh5ValorPortabilidadeCreditoSaida" >= 0 ),
  CONSTRAINT CK_ML_FEATURE_STORE_RAZAOCREDITOTOMADO CHECK ( "RazaoCreditoTomado" >= 0 ),
  CONSTRAINT CK_ML_FEATURE_STORE_SHAREOFWALLET_CARTAO CHECK ( "ShareOfWallet_CARTAO" >= 0 ),
  CONSTRAINT CK_ML_FEATURE_STORE_SHAREOFWALLET_CHEQUE_ESPECIAL CHECK ( "ShareOfWallet_CHEQUE_ESPECIAL" >= 0 ),
  CONSTRAINT CK_ML_FEATURE_STORE_SHAREOFWALLET_EMPRESTIMO CHECK ( "ShareOfWallet_EMPRESTIMO" >= 0 ),
  CONSTRAINT CK_ML_FEATURE_STORE_SHAREOFWALLET_FINANCIAMENTO CHECK ( "ShareOfWallet_FINANCIAMENTO" >= 0 ),
  CONSTRAINT CK_ML_FEATURE_STORE_SHAREOFWALLET_GERAL CHECK ( "ShareOfWallet_GERAL" >= 0 ),
  CONSTRAINT CK_ML_FEATURE_STORE_SHAREOFWALLET_IMOBILIARIO CHECK ( "ShareOfWallet_IMOBILIARIO" >= 0 ),
  CONSTRAINT CK_ML_FEATURE_STORE_SHAREOFWALLET_LIMITE CHECK ( "ShareOfWallet_LIMITE" >= 0 ),
  CONSTRAINT CK_ML_FEATURE_STORE_SHAREOFWALLET_OUTROS CHECK ( "ShareOfWallet_OUTROS" >= 0 ),
  CONSTRAINT CK_ML_FEATURE_STORE_VEGTOTSCORE CHECK ( "VegTotScore" >= 0 ),
  CONSTRAINT CK_ML_FEATURE_STORE_VEQFREQMENSALACUMULADACAPTACAORELATIVA CHECK ( "VeqFreqMensalAcumuladaCaptacaoRelativa" >= 0 ),
  CONSTRAINT CK_ML_FEATURE_STORE_VEQFREQMENSALACUMULADACOMPRAUSORELATIVA CHECK ( "VeqFreqMensalAcumuladaCompraUsoRelativa" >= 0 ),
  CONSTRAINT CK_ML_FEATURE_STORE_VEQFREQMENSALACUMULADACREDITORELATIVA CHECK ( "VeqFreqMensalAcumuladaCreditoRelativa" >= 0 ),
  CONSTRAINT CK_ML_FEATURE_STORE_VEQFREQMENSALACUMULADARELATIVA CHECK ( "VeqFreqMensalAcumuladaRelativa" >= 0 )
);

-- ======================================================================================
-- ML_MODEL_REGISTRY
-- ======================================================================================
-- Sequence do identificador, iniciada em 1
CREATE SEQUENCE IF NOT EXISTS dk.SEQ_ML_MODEL_REGISTRY START 1;

-- Tabela espelho do Oracle
CREATE TABLE IF NOT EXISTS dk.ML_MODEL_REGISTRY (
  ID_ML_MODEL_REGISTRY                     INTEGER        DEFAULT nextval('dk.SEQ_ML_MODEL_REGISTRY') NOT NULL,
  DATA_REFERENCIA                          DATE           NOT NULL,
  ID_ML_FEATURE_GENERATION                 INTEGER        NOT NULL,
  PREDICTION_HORIZON                       UTINYINT       NOT NULL,
  TARGET_MODEL                             VARCHAR        NOT NULL,
  ORCHESTRATOR                             ENUM('TARGETS', 'HAMILTON') NOT NULL,
  RUNTIME_LANGUAGE                         ENUM('JULIA', 'MOJO', 'PYTHON', 'R') NOT NULL,
  CREATED_AT                               TIMESTAMP      DEFAULT current_timestamp NOT NULL,
  CONSTRAINT PK_ML_MODEL_REGISTRY PRIMARY KEY (ID_ML_MODEL_REGISTRY),
  CONSTRAINT FK_ML_MODEL_REGISTRY_ID_ML_FEATURE_GENERATION FOREIGN KEY (ID_ML_FEATURE_GENERATION) REFERENCES dk.ML_FEATURE_GENERATION (ID_ML_FEATURE_GENERATION),
  CONSTRAINT CK_ML_MODEL_REGISTRY_PREDICTION_HORIZON CHECK ( PREDICTION_HORIZON BETWEEN 1 AND 60 ),
  CONSTRAINT CK_ML_MODEL_REGISTRY_DATA_REFERENCIA CHECK ( DATA_REFERENCIA = date_trunc('month', DATA_REFERENCIA)::DATE ),
  CONSTRAINT CK_ML_MODEL_REGISTRY_TARGET_MODEL CHECK ( regexp_matches(TARGET_MODEL, '^[a-zA-Z0-9]+(_[a-zA-Z0-9]+)*$') )
);

-- ======================================================================================
-- ML_MODEL_ARTIFACT
-- ======================================================================================
-- Tabela espelho do Oracle
CREATE TABLE IF NOT EXISTS dk.ML_MODEL_ARTIFACT (
  ID_ML_MODEL_REGISTRY                     INTEGER        NOT NULL,
  ID_ML_LIBRARY_ARTIFACT                   INTEGER        NOT NULL,
  CONTENT_HASH256                          VARCHAR        NOT NULL,
  CONTENT_METADATA                         BLOB           NOT NULL,
  CONTENT_TEXT                             BLOB           ,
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

-- ======================================================================================
-- ML_MODEL_TARGET
-- ======================================================================================
-- Tabela espelho do Oracle
CREATE TABLE IF NOT EXISTS dk.ML_MODEL_TARGET (
  ID_ML_MODEL_REGISTRY                     INTEGER        NOT NULL,
  ID_ML_FEATURE_GENERATION                 INTEGER        NOT NULL,
  DATA_REFERENCIA                          DATE           NOT NULL,
  SEQUENCIA_CLIENTE                        INTEGER        NOT NULL,
  EVENT_DATE                               DATE           NOT NULL,
  RESAMPLE_SPLIT                           ENUM('TRAIN', 'VALID', 'TEST') NOT NULL,
  RESAMPLE_WEIGHT                          DECIMAL(8,4)   DEFAULT 1.0 NOT NULL,
  TARGET_VALUE                             DECIMAL(18,6)  DEFAULT 0 NOT NULL,
  TARGET_CLASS                             VARCHAR        ,
  CONSTRAINT PK_ML_MODEL_TARGET PRIMARY KEY (ID_ML_MODEL_REGISTRY, DATA_REFERENCIA, SEQUENCIA_CLIENTE),
  CONSTRAINT FK_ML_MODEL_TARGET_ID_ML_MODEL_REGISTRY FOREIGN KEY (ID_ML_MODEL_REGISTRY) REFERENCES dk.ML_MODEL_REGISTRY (ID_ML_MODEL_REGISTRY),
  CONSTRAINT FK_ML_MODEL_TARGET_ID_ML_FEATURE_GENERATION FOREIGN KEY (ID_ML_FEATURE_GENERATION) REFERENCES dk.ML_FEATURE_GENERATION (ID_ML_FEATURE_GENERATION),
  CONSTRAINT CK_ML_MODEL_TARGET_EVENT_DATE CHECK ( EVENT_DATE = date_trunc('month', EVENT_DATE)::DATE AND EVENT_DATE <= DATA_REFERENCIA ),
  CONSTRAINT CK_ML_MODEL_TARGET_RESAMPLE_WEIGHT CHECK ( RESAMPLE_WEIGHT > 0 ),
  CONSTRAINT CK_ML_MODEL_TARGET_CLASS CHECK ( regexp_matches(TARGET_CLASS, '^[a-zA-Z0-9]+(_[a-zA-Z0-9]+)*$') )
);

-- ======================================================================================
-- ML_MODEL_PREDICTION
-- ======================================================================================
-- Tabela espelho do Oracle
CREATE TABLE IF NOT EXISTS dk.ML_MODEL_PREDICTION (
  ID_ML_MODEL_REGISTRY                     INTEGER        NOT NULL,
  ID_ML_FEATURE_GENERATION                 INTEGER        NOT NULL,
  DATA_REFERENCIA                          DATE           NOT NULL,
  SEQUENCIA_CLIENTE                        INTEGER        NOT NULL,
  PREDICTION_VALUE                         DECIMAL(18,6)  NOT NULL,
  PREDICTION_CLASS                         VARCHAR        ,
  PREDICTION_DETAILS                       VARCHAR        ,
  CONSTRAINT PK_ML_MODEL_PREDICTION PRIMARY KEY (ID_ML_MODEL_REGISTRY, DATA_REFERENCIA, SEQUENCIA_CLIENTE),
  CONSTRAINT FK_ML_MODEL_PREDICTION_ID_ML_MODEL_REGISTRY FOREIGN KEY (ID_ML_MODEL_REGISTRY) REFERENCES dk.ML_MODEL_REGISTRY (ID_ML_MODEL_REGISTRY),
  CONSTRAINT FK_ML_MODEL_PREDICTION_ID_ML_FEATURE_GENERATION FOREIGN KEY (ID_ML_FEATURE_GENERATION) REFERENCES dk.ML_FEATURE_GENERATION (ID_ML_FEATURE_GENERATION),
  CONSTRAINT CK_ML_MODEL_PREDICTION_DATA_REFERENCIA CHECK ( DATA_REFERENCIA = date_trunc('month', DATA_REFERENCIA)::DATE ),
  CONSTRAINT CK_ML_MODEL_PREDICTION_CLASS CHECK ( regexp_matches(PREDICTION_CLASS, '^[a-zA-Z0-9]+(_[a-zA-Z0-9]+)*$') ),
  CONSTRAINT CK_ML_MODEL_PREDICTION_DETAILS CHECK ( json_valid(PREDICTION_DETAILS))
);

-- ======================================================================================
-- VW_ML_MODEL_ARTIFACT_TUNE_MODEL_XGBOOST_BINARY_LOGISTIC
-- ======================================================================================
-- Candidatos do tuning em colunas, com o contexto do modelo
CREATE OR REPLACE VIEW dk.VW_ML_MODEL_ARTIFACT_TUNE_MODEL_XGBOOST_BINARY_LOGISTIC AS
WITH artefato AS (
  -- Artefato de tuning de cada modelo, com o JSON decodificado
  SELECT a.ID_ML_MODEL_REGISTRY,
         decode(a.CONTENT_JSON)::JSON AS conteudo
    FROM dk.ML_MODEL_ARTIFACT a
    JOIN dk.ML_LIBRARY_ARTIFACT l
      ON l.ID_ML_LIBRARY_ARTIFACT = a.ID_ML_LIBRARY_ARTIFACT
   WHERE l.ARTIFACT_OBJECT = 'TUNE_MODEL_XGBOOST_BINARY_LOGISTIC'
),
candidato AS (
  -- Um registro por candidato avaliado
  SELECT ID_ML_MODEL_REGISTRY,
         unnest(json_extract(conteudo, '$.candidates[*]')) AS c
    FROM artefato
)
SELECT r.ID_ML_MODEL_REGISTRY,
       r.DATA_REFERENCIA,
       r.TARGET_MODEL,
       r.PREDICTION_HORIZON,
       g.LANDMARK_WINDOW,
       g.SUMMARY_WINDOW,
       CAST(k.c->>'candidate_id'      AS INTEGER) AS CANDIDATE_ID,
       CAST(k.c->>'eta'               AS DOUBLE)  AS ETA,
       CAST(k.c->>'max_depth'         AS INTEGER) AS MAX_DEPTH,
       CAST(k.c->>'min_child_weight'  AS DOUBLE)  AS MIN_CHILD_WEIGHT,
       CAST(k.c->>'subsample'         AS DOUBLE)  AS SUBSAMPLE,
       CAST(k.c->>'colsample_bytree'  AS DOUBLE)  AS COLSAMPLE_BYTREE,
       CAST(k.c->>'gamma'             AS DOUBLE)  AS GAMMA,
       CAST(k.c->>'lambda'            AS DOUBLE)  AS LAMBDA,
       CAST(k.c->>'alpha'             AS DOUBLE)  AS ALPHA,
       CAST(k.c->>'max_delta_step'    AS DOUBLE)  AS MAX_DELTA_STEP,
       CAST(k.c->>'scale_pos_weight'  AS DOUBLE)  AS SCALE_POS_WEIGHT,
       CAST(k.c->>'nrounds'           AS INTEGER) AS NROUNDS,
       CAST(k.c->>'score'             AS DOUBLE)  AS SCORE
  FROM candidato k
  JOIN dk.ML_MODEL_REGISTRY r
    ON r.ID_ML_MODEL_REGISTRY = k.ID_ML_MODEL_REGISTRY
  JOIN dk.ML_FEATURE_GENERATION g
    ON g.ID_ML_FEATURE_GENERATION = r.ID_ML_FEATURE_GENERATION;

-- ======================================================================================
-- Carga das tabelas de biblioteca a partir do Oracle
-- ======================================================================================
-- Metodos da biblioteca
INSERT INTO dk.ML_LIBRARY_METHOD BY NAME SELECT * FROM ora.ML_LIBRARY_METHOD;

-- Tipos de artefato da biblioteca
INSERT INTO dk.ML_LIBRARY_ARTIFACT BY NAME SELECT * FROM ora.ML_LIBRARY_ARTIFACT;

-- Fim
