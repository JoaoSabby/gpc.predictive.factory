/*
#' @title Criação das tabelas ML_* da Predictive Factory no Oracle Database
#'
#' @description
#' Cria, no schema do Oracle Database 19c (19.32 EE), as nove tabelas `ML_*` da
#' Predictive Factory, na ordem das chaves estrangeiras. É o script único das tabelas no
#' Oracle, onde elas nascem; as mesmas tabelas existem no banco nativo do DuckDB (`dk`),
#' criadas por `duckdb_predictive_factory_create_tables_ML.sql`.
#'
#' @details
#' Cada tabela mantém o seu bloco de documentação, com particionamento, compressão,
#' armazenamento de LOBs, restrições, índices e annotations, na ordem:
#'
#' 1. `ML_LIBRARY_METHOD` e `ML_LIBRARY_ARTIFACT` (biblioteca);
#' 1. `ML_FEATURE_GENERATION`, `ML_FEATURE_LINEAGE` e `ML_FEATURE_STORE` (features);
#' 1. `ML_MODEL_REGISTRY`, `ML_MODEL_ARTIFACT`, `ML_MODEL_TARGET` e
#'     `ML_MODEL_PREDICTION` (modelo).
#'
#' O script é executado uma única vez no SQL*Plus ou no SQLcl, com `SET DEFINE OFF` e
#' `SET SQLBLANKLINES ON`, e grava o log em
#' `/soft/bdq/log/ufrgs/gpc.predictive.factory/oracle/`.
#'
#' @references
#' Oracle. Oracle Database SQL Language Reference 19c: CREATE TABLE.
#' https://docs.oracle.com/en/database/oracle/oracle-database/19/sqlrf/CREATE-TABLE.html
#'
#' @md
#'
#' @author
#' {{< include /docs/authors.qmd >}}
*/
-- Para aceitar caracteres especiais na execucao de scripts
SET DEFINE OFF;

-- Aceita quebra de linha para campo DESCRIPTION
SET SQLBLANKLINES ON;

-- Inicia a gravacao do log de saida
SPOOL /soft/bdq/log/ufrgs/gpc.predictive.factory/oracle/oracle_predictive_factory_create_tables_ML.log

-- ======================================================================================
-- ML_LIBRARY_METHOD
-- ======================================================================================
/*
#' @title Criação da tabela ML_LIBRARY_METHOD e carga inicial dos métodos
#'
#' @description
#' Cria o catálogo de métodos (algoritmos, métricas e técnicas) do predictive.factory e
#' carrega os métodos usados pelos artefatos essenciais. Os contratos JSON dos artefatos
#' referenciam cada método pelo identificador `ID_ML_LIBRARY_METHOD`.
#'
#' @details
#' A tabela substitui `ML_EXPLANATION_METHOD`, `ML_LEARNING_TASK` e
#' `ML_SAMPLING_STRATEGY`. O método não recebe categoria: o papel de cada uso é declarado
#' no contrato do artefato, no campo `method_role`, pois um mesmo método pode servir a
#' tarefas diferentes.
#'
#' Etapas:
#'
#' 1. Cria a tabela, com a descrição em CLOB armazenada na linha.
#' 1. Cria o índice e as restrições de chave primária, de nome único e de estágio.
#' 1. Inclui os métodos `XGBOOST`, `PR_AUC`, `ROC_AUC`, `SENSITIVITY`, `SPECIFICITY`,
#'     `ACCURACY` e `BAYESIAN_OPTIMIZATION`, com estágio `BUILT_IN`.
#'
#' Dependências: nenhuma.
#'
#' Convenções do projeto:
#'
#' - Dados em `BDQ_001_DUUD` e índices em `BDQ_001_IUUB`; `LOGGING` em tabelas e LOBs.
#' - Chave estrangeira para tabela que não é `ML_*`: `RELY DISABLE NOVALIDATE`.
#' - Anotações `TABLE_ORIGIN`, `TABLE_ROLE` e `TABLE_LIFECYCLE` (Oracle 19.28 ou
#'     superior).
#'
#' @references
#' 1. ORACLE. *Oracle Database SQL Language Reference 19c*: CREATE TABLE.
#'     https://docs.oracle.com/en/database/oracle/oracle-database/19/sqlrf/CREATE-TABLE.html
#' 1. ORACLE. *Oracle Database New Features 19c*: Release Update 19.28.
#'     https://docs.oracle.com/en/database/oracle/oracle-database/19/newft/ru-19-28.html
#' 1. ORACLE. *Oracle Database SecureFiles and Large Objects Developer's Guide 19c*.
#'     https://docs.oracle.com/en/database/oracle/oracle-database/19/adlob/
#'
#' @md
#'
#' @author
#' {{< include /docs/authors.qmd >}}
*/

-- Criacao da tabela de metodos
CREATE TABLE ML_LIBRARY_METHOD (
  ID_ML_LIBRARY_METHOD NUMBER(4)          NOT NULL,
  METHOD_NAME          VARCHAR2(60 BYTE)  NOT NULL,
  METHOD_LITERATURE    VARCHAR2(100 BYTE) NOT NULL,
  METHOD_STAGE         VARCHAR2(15 BYTE)  NOT NULL,
  METHOD_DESCRIPTION   CLOB               NOT NULL
)
SEGMENT CREATION DEFERRED
ORGANIZATION HEAP
TABLESPACE BDQ_001_DUUD
PCTFREE 0
INITRANS 1
ANNOTATIONS (
  TABLE_ORIGIN    'PREDICTIVE_FACTORY',
  TABLE_ROLE      'LIBRARY',
  TABLE_LIFECYCLE 'ACTIVE'
)
STORAGE (
  BUFFER_POOL DEFAULT
  FLASH_CACHE DEFAULT
  CELL_FLASH_CACHE DEFAULT
)
LOGGING
NOCOMPRESS
NO INMEMORY
LOB (METHOD_DESCRIPTION) STORE AS SECUREFILE LOB_ML_LIBRARY_METHOD_DESCRIPTION (
  TABLESPACE BDQ_001_DUUD
  ENABLE STORAGE IN ROW
  RETENTION AUTO
  DEDUPLICATE
  COMPRESS HIGH
  DECRYPT
  NOCACHE
  LOGGING
)
READ WRITE
NOCACHE
RESULT_CACHE (MODE DEFAULT)
NOPARALLEL
NOROWDEPENDENCIES
DISABLE ROW MOVEMENT;

-- Indice da chave primaria
CREATE UNIQUE INDEX PK_ML_LIBRARY_METHOD
ON ML_LIBRARY_METHOD (ID_ML_LIBRARY_METHOD)
TABLESPACE BDQ_001_IUUB
PCTFREE 0
INITRANS 2
STORAGE (BUFFER_POOL DEFAULT)
LOGGING
NOCOMPRESS
NOPARALLEL;

-- Restricoes
ALTER TABLE ML_LIBRARY_METHOD ADD (
  -- PK_ML_LIBRARY_METHOD
  CONSTRAINT PK_ML_LIBRARY_METHOD
    PRIMARY KEY (ID_ML_LIBRARY_METHOD)
    USING INDEX PK_ML_LIBRARY_METHOD
    ENABLE VALIDATE,
  -- UK_ML_LIBRARY_METHOD_NAME
  CONSTRAINT UK_ML_LIBRARY_METHOD_NAME
    UNIQUE (METHOD_NAME)
    ENABLE VALIDATE,
  -- CK_ML_LIBRARY_METHOD_STAGE
  CONSTRAINT CK_ML_LIBRARY_METHOD_STAGE CHECK (
    METHOD_STAGE IN (
      'EXTENSIBLE',
      'BACKLOG',
      'RESEARCH',
      'DEVELOPMENT',
      'BUILT_IN',
      'DEPRECATED',
      'RETIRED'
    )
  ) ENABLE VALIDATE
);

-- Carga inicial dos metodos usados pelos artefatos essenciais
INSERT INTO ML_LIBRARY_METHOD (
  ID_ML_LIBRARY_METHOD, METHOD_NAME, METHOD_LITERATURE, METHOD_STAGE, METHOD_DESCRIPTION
) VALUES (
  1, 'XGBOOST', 'EXTREME GRADIENT BOOSTING', 'BUILT_IN',
  q'~**Definição Matemática**
Ensemble aditivo de $K$ árvores de regressão ajustadas sequencialmente por boosting de gradiente, com regularização da complexidade de cada árvore:
$$\hat{y}_i = \sum_{k=1}^{K} f_k(x_i), \qquad \mathcal{L} = \sum_{i} l(y_i, \hat{y}_i) + \sum_{k} \Omega(f_k), \qquad \Omega(f) = \gamma T + \tfrac{1}{2} \lambda \lVert w \rVert^2$$
em que $T$ é o número de folhas e $w$ o vetor de pesos das folhas.

**Interpretação**
Cada nova árvore aproxima o gradiente da função de perda em relação à predição corrente; $\gamma$ e $\lambda$ controlam o sobreajuste.

**Referências**
1. CHEN, T.; GUESTRIN, C. XGBoost: A Scalable Tree Boosting System. *Proceedings of the 22nd ACM SIGKDD International Conference on Knowledge Discovery and Data Mining*, p. 785-794, 2016. DOI: 10.1145/2939672.2939785.~'
);

INSERT INTO ML_LIBRARY_METHOD (
  ID_ML_LIBRARY_METHOD, METHOD_NAME, METHOD_LITERATURE, METHOD_STAGE, METHOD_DESCRIPTION
) VALUES (
  2, 'PR_AUC', 'AREA UNDER THE PRECISION-RECALL CURVE', 'BUILT_IN',
  q'~**Definição Matemática**
Área sob a curva de precisão ($P$) em função da revocação ($R$), percorrendo todos os limiares de decisão:
$$\text{PR-AUC} = \int_0^1 P(R)\, dR, \qquad P = \frac{TP}{TP + FP}, \qquad R = \frac{TP}{TP + FN}$$

**Interpretação**
Concentra a avaliação na classe positiva; é mais informativa que a ROC-AUC quando as classes são desbalanceadas. O valor de referência de um classificador aleatório é a prevalência da classe positiva.

**Referências**
1. DAVIS, J.; GOADRICH, M. The Relationship Between Precision-Recall and ROC Curves. *Proceedings of the 23rd International Conference on Machine Learning*, p. 233-240, 2006.
2. SAITO, T.; REHMSMEIER, M. The Precision-Recall Plot Is More Informative than the ROC Plot When Evaluating Binary Classifiers on Imbalanced Datasets. *PLoS ONE*, 10(3), e0118432, 2015.~'
);

INSERT INTO ML_LIBRARY_METHOD (
  ID_ML_LIBRARY_METHOD, METHOD_NAME, METHOD_LITERATURE, METHOD_STAGE, METHOD_DESCRIPTION
) VALUES (
  3, 'ROC_AUC', 'AREA UNDER THE RECEIVER OPERATING CHARACTERISTIC CURVE', 'BUILT_IN',
  q'~**Definição Matemática**
Área sob a curva da taxa de verdadeiros positivos ($TPR$) em função da taxa de falsos positivos ($FPR$), equivalente à probabilidade de um positivo receber escore maior que um negativo:
$$\text{ROC-AUC} = \int_0^1 TPR\, d(FPR) = P\big(s(x^{+}) > s(x^{-})\big)$$

**Interpretação**
Mede a capacidade de ordenação do modelo independentemente do limiar; o valor 0,5 corresponde a um classificador aleatório.

**Referências**
1. FAWCETT, T. An Introduction to ROC Analysis. *Pattern Recognition Letters*, 27(8), p. 861-874, 2006.~'
);

INSERT INTO ML_LIBRARY_METHOD (
  ID_ML_LIBRARY_METHOD, METHOD_NAME, METHOD_LITERATURE, METHOD_STAGE, METHOD_DESCRIPTION
) VALUES (
  4, 'SENSITIVITY', 'SENSITIVITY (TRUE POSITIVE RATE)', 'BUILT_IN',
  q'~**Definição Matemática**
Proporção de positivos corretamente classificados, para um limiar de decisão fixado:
$$\text{Sensitivity} = \frac{TP}{TP + FN}$$

**Interpretação**
Indica quantos eventos reais o modelo identifica; também denominada revocação (*recall*).

**Referências**
1. ALTMAN, D. G.; BLAND, J. M. Diagnostic Tests 1: Sensitivity and Specificity. *BMJ*, 308(6943), p. 1552, 1994.~'
);

INSERT INTO ML_LIBRARY_METHOD (
  ID_ML_LIBRARY_METHOD, METHOD_NAME, METHOD_LITERATURE, METHOD_STAGE, METHOD_DESCRIPTION
) VALUES (
  5, 'SPECIFICITY', 'SPECIFICITY (TRUE NEGATIVE RATE)', 'BUILT_IN',
  q'~**Definição Matemática**
Proporção de negativos corretamente classificados, para um limiar de decisão fixado:
$$\text{Specificity} = \frac{TN}{TN + FP}$$

**Interpretação**
Indica quantos não eventos o modelo preserva como negativos; complementa a sensibilidade.

**Referências**
1. ALTMAN, D. G.; BLAND, J. M. Diagnostic Tests 1: Sensitivity and Specificity. *BMJ*, 308(6943), p. 1552, 1994.~'
);

INSERT INTO ML_LIBRARY_METHOD (
  ID_ML_LIBRARY_METHOD, METHOD_NAME, METHOD_LITERATURE, METHOD_STAGE, METHOD_DESCRIPTION
) VALUES (
  6, 'ACCURACY', 'ACCURACY', 'BUILT_IN',
  q'~**Definição Matemática**
Proporção de classificações corretas, para um limiar de decisão fixado:
$$\text{Accuracy} = \frac{TP + TN}{TP + TN + FP + FN}$$

**Interpretação**
Em classes desbalanceadas, a acurácia é dominada pela classe majoritária e deve ser lida em conjunto com sensibilidade, especificidade e PR-AUC.

**Referências**
1. JAPKOWICZ, N.; SHAH, M. *Evaluating Learning Algorithms: A Classification Perspective*. Cambridge University Press, 2011.~'
);

INSERT INTO ML_LIBRARY_METHOD (
  ID_ML_LIBRARY_METHOD, METHOD_NAME, METHOD_LITERATURE, METHOD_STAGE, METHOD_DESCRIPTION
) VALUES (
  7, 'BAYESIAN_OPTIMIZATION', 'BAYESIAN OPTIMIZATION WITH GAUSSIAN PROCESSES', 'BUILT_IN',
  q'~**Definição Matemática**
Otimização sequencial de uma função custosa $f$ por meio de um modelo substituto, em geral um processo gaussiano, e de uma função de aquisição $\alpha$ que escolhe o próximo ponto avaliado:
$$x_{t+1} = \arg\max_{x} \, \alpha(x \mid \mathcal{D}_t), \qquad \mathcal{D}_t = \{(x_j, f(x_j))\}_{j=1}^{t}$$

**Interpretação**
Equilibra exploração e aproveitamento do espaço de hiperparâmetros, reduzindo o número de ajustes do modelo necessários.

**Referências**
1. SNOEK, J.; LAROCHELLE, H.; ADAMS, R. P. Practical Bayesian Optimization of Machine Learning Algorithms. *Advances in Neural Information Processing Systems*, 25, 2012.~'
);

INSERT INTO ML_LIBRARY_METHOD (
  ID_ML_LIBRARY_METHOD, METHOD_NAME, METHOD_LITERATURE, METHOD_STAGE, METHOD_DESCRIPTION
) VALUES (
  8, 'ZERO_VARIANCE_FILTER', 'ZERO VARIANCE FILTER', 'BUILT_IN',
  q'~**Definição Matemática**
Remove a feature $x_j$ quando ela é constante na base de treino:
$$\operatorname{Var}(x_j) = 0 \iff x_{ij} = x_{1j} \;\; \forall i$$

**Interpretação**
Feature constante não contém informação para separar as classes. É um filtro não supervisionado: não consulta o target.

**Referências**
1. KUHN, M.; JOHNSON, K. *Feature Engineering and Selection: A Practical Approach for Predictive Models*. Chapman and Hall/CRC, 2019.~'
);

INSERT INTO ML_LIBRARY_METHOD (
  ID_ML_LIBRARY_METHOD, METHOD_NAME, METHOD_LITERATURE, METHOD_STAGE, METHOD_DESCRIPTION
) VALUES (
  9, 'NEAR_ZERO_VARIANCE_FILTER', 'NEAR ZERO VARIANCE FILTER (MODAL FREQUENCY)', 'BUILT_IN',
  q'~**Definição Matemática**
Remove a feature $x_j$ quando a frequência relativa da sua moda atinge o limiar $\tau$ na base de treino:
$$\max_{v} \frac{1}{n} \sum_{i=1}^{n} \mathbb{1}(x_{ij} = v) \ge \tau$$

**Interpretação**
Feature quase constante tem pouca informação e pode causar instabilidade na reamostragem. No projeto, $\tau = 0{,}995$.

**Referências**
1. KUHN, M.; JOHNSON, K. *Feature Engineering and Selection: A Practical Approach for Predictive Models*. Chapman and Hall/CRC, 2019.~'
);

INSERT INTO ML_LIBRARY_METHOD (
  ID_ML_LIBRARY_METHOD, METHOD_NAME, METHOD_LITERATURE, METHOD_STAGE, METHOD_DESCRIPTION
) VALUES (
  10, 'CORRELATION_FILTER', 'CORRELATION FILTER', 'BUILT_IN',
  q'~**Definição Matemática**
Para cada par de features $(x_j, x_k)$ com correlação absoluta igual ou superior ao limiar $\rho$ na base de treino, mantém apenas uma:
$$|r(x_j, x_k)| \ge \rho \Rightarrow \text{remover } x_j \text{ ou } x_k$$

**Interpretação**
Features redundantes não acrescentam informação e dificultam a interpretação das importâncias. No projeto, $\rho = 0{,}995$.

**Referências**
1. GUYON, I.; ELISSEEFF, A. An Introduction to Variable and Feature Selection. *Journal of Machine Learning Research*, 3, p. 1157-1182, 2003.~'
);

-- Efetivacao da carga
COMMIT;


-- ======================================================================================
-- ML_LIBRARY_ARTIFACT
-- ======================================================================================
/*
#' @title Criação da tabela ML_LIBRARY_ARTIFACT e carga dos artefatos essenciais
#'
#' @description
#' Cria o catálogo dos tipos de artefato que o pipeline pode gravar e carrega os artefatos
#' essenciais, cada um com seu contrato JSON em `ARTIFACT_CONTRACT`.
#'
#' @details
#' O nome do artefato (`ARTIFACT_OBJECT`) segue o nome da função que o produz, em
#' maiúsculas e snake_case, seguido da especificação. O contrato segue o schema
#' `urn:predictive-factory:schemas:artifact-contract:compound:v2`. `ARTIFACT_STORAGE`
#' define a coluna de `ML_MODEL_ARTIFACT` que recebe o conteúdo.
#'
#' Etapas:
#'
#' 1. Cria a tabela, com o contrato em BLOB.
#' 1. Cria o índice e as restrições de chave primária, nome único, domínios e JSON.
#' 1. Inclui os catorze artefatos essenciais; um bloco PL/SQL converte cada contrato de CLOB
#'     para BLOB em UTF-8 (AL32UTF8).
#'
#' Dependências: nenhuma.
#'
#' Convenções do projeto:
#'
#' - Dados em `BDQ_001_DUUD` e índices em `BDQ_001_IUUB`; `LOGGING` em tabelas e LOBs.
#' - Chave estrangeira para tabela que não é `ML_*`: `RELY DISABLE NOVALIDATE`.
#' - Anotações `TABLE_ORIGIN`, `TABLE_ROLE` e `TABLE_LIFECYCLE` (Oracle 19.28 ou
#'     superior).
#'
#' @references
#' 1. ORACLE. *Oracle Database SQL Language Reference 19c*: CREATE TABLE.
#'     https://docs.oracle.com/en/database/oracle/oracle-database/19/sqlrf/CREATE-TABLE.html
#' 1. ORACLE. *Oracle Database New Features 19c*: Release Update 19.28.
#'     https://docs.oracle.com/en/database/oracle/oracle-database/19/newft/ru-19-28.html
#' 1. ORACLE. *Oracle Database SecureFiles and Large Objects Developer's Guide 19c*.
#'     https://docs.oracle.com/en/database/oracle/oracle-database/19/adlob/
#' 1. ORACLE. *Oracle Database JSON Developer's Guide 19c*.
#'     https://docs.oracle.com/en/database/oracle/oracle-database/19/adjsn/
#' 1. JSON SCHEMA. *JSON Schema Draft 2020-12*. https://json-schema.org/draft/2020-12
#'
#' @md
#'
#' @author
#' {{< include /docs/authors.qmd >}}
*/

-- Criacao da tabela de tipos de artefato
CREATE TABLE ML_LIBRARY_ARTIFACT (
  ID_ML_LIBRARY_ARTIFACT NUMBER(4)         NOT NULL, -- 1
  ARTIFACT_OBJECT        VARCHAR2(60 BYTE) NOT NULL, -- LOG_PIPELINE_ENVIRONMENT
  ARTIFACT_DOMAIN        VARCHAR2(15 BYTE) NOT NULL, -- AUDIT
  ARTIFACT_FORMAT        VARCHAR2(15 BYTE) NOT NULL, -- JSON
  ARTIFACT_TYPE          VARCHAR2(15 BYTE) NOT NULL, -- DOCUMENT
  ARTIFACT_STORAGE       VARCHAR2(15 BYTE) NOT NULL, -- JSON
  ARTIFACT_CONTRACT      BLOB              NOT NULL  -- contrato JSON do tipo de artefato
)
SEGMENT CREATION DEFERRED
ORGANIZATION HEAP
TABLESPACE BDQ_001_DUUD
PCTFREE 0
INITRANS 1
ANNOTATIONS (
  TABLE_ORIGIN    'PREDICTIVE_FACTORY',
  TABLE_ROLE      'LIBRARY',
  TABLE_LIFECYCLE 'ACTIVE'
)
STORAGE (
  BUFFER_POOL DEFAULT
  FLASH_CACHE DEFAULT
  CELL_FLASH_CACHE DEFAULT
)
LOGGING
NOCOMPRESS
NO INMEMORY
LOB (ARTIFACT_CONTRACT) STORE AS SECUREFILE LOB_ML_LIBRARY_ARTIFACT_CONTRACT (
  TABLESPACE BDQ_001_DUUD
  DISABLE STORAGE IN ROW
  RETENTION AUTO
  DEDUPLICATE
  COMPRESS HIGH
  DECRYPT
  NOCACHE
  LOGGING
)
READ WRITE
NOCACHE
RESULT_CACHE (MODE DEFAULT)
NOPARALLEL
NOROWDEPENDENCIES
DISABLE ROW MOVEMENT;

-- Indice da chave primaria
CREATE UNIQUE INDEX PK_ML_LIBRARY_ARTIFACT
ON ML_LIBRARY_ARTIFACT (ID_ML_LIBRARY_ARTIFACT)
TABLESPACE BDQ_001_IUUB
PCTFREE 0
INITRANS 2
STORAGE (BUFFER_POOL DEFAULT)
LOGGING
NOCOMPRESS
NOPARALLEL;

-- Restricoes
ALTER TABLE ML_LIBRARY_ARTIFACT ADD (
  -- PK_ML_LIBRARY_ARTIFACT
  CONSTRAINT PK_ML_LIBRARY_ARTIFACT PRIMARY KEY (ID_ML_LIBRARY_ARTIFACT)
  USING INDEX PK_ML_LIBRARY_ARTIFACT ENABLE VALIDATE,
  -- UK_ML_LIBRARY_ARTIFACT_OBJECT
  CONSTRAINT UK_ML_LIBRARY_ARTIFACT_OBJECT
  UNIQUE (ARTIFACT_OBJECT) ENABLE VALIDATE,
  -- CK_ML_LIBRARY_ARTIFACT_OBJECT
  CONSTRAINT CK_ML_LIBRARY_ARTIFACT_OBJECT CHECK (
    REGEXP_LIKE(
      ARTIFACT_OBJECT, '^[A-Z][A-Z0-9]*(_[A-Z0-9]+)*$', 'c'
    )
  ) ENABLE VALIDATE,
  -- CK_ML_LIBRARY_ARTIFACT_DOMAIN
  CONSTRAINT CK_ML_LIBRARY_ARTIFACT_DOMAIN CHECK (
    ARTIFACT_DOMAIN IN (
      'DATA', 'FEATURE', 'MODEL',
      'EXPLAIN', 'AUDIT', 'DECISION'
    )
  ) ENABLE VALIDATE,
  -- CK_ML_LIBRARY_ARTIFACT_FORMAT
  CONSTRAINT CK_ML_LIBRARY_ARTIFACT_FORMAT CHECK (
    ARTIFACT_FORMAT IN (
      'BINARY', 'HTML', 'JPEG', 'JSON', 'LATEX',
      'MARKDOWN', 'ONNX', 'PARQUET', 'PDF', 'PNG',
      'QS2', 'RDS', 'SQL', 'TEXT', 'TOML', 'YAML', 'ZIP'
    )
  ) ENABLE VALIDATE,
  -- CK_ML_LIBRARY_ARTIFACT_TYPE
  CONSTRAINT CK_ML_LIBRARY_ARTIFACT_TYPE CHECK (
    ARTIFACT_TYPE IN (
      'ARCHIVE', 'MATRIX', 'MODEL', 'MAPPING', 'TABLE',
      'REPORT', 'SCRIPT', 'SCHEMA', 'GRAPH',
      'DOCUMENT', 'LOG'
    )
  ) ENABLE VALIDATE,
  -- CK_ML_LIBRARY_ARTIFACT_STORAGE
  CONSTRAINT CK_ML_LIBRARY_ARTIFACT_STORAGE CHECK (
    ARTIFACT_STORAGE IN ('TEXT', 'JSON', 'RAW', 'RAW_COMPRESS')
  ) ENABLE VALIDATE,
  -- CK_ML_LIBRARY_ARTIFACT_CONTRACT
  CONSTRAINT CK_ML_LIBRARY_ARTIFACT_CONTRACT CHECK (
    ARTIFACT_CONTRACT IS JSON FORMAT JSON STRICT WITH UNIQUE KEYS
  ) ENABLE VALIDATE
);

-- Carga inicial dos artefatos essenciais com seus contratos JSON
DECLARE
  -- Converte o contrato de CLOB para BLOB em UTF-8 (AL32UTF8)
  FUNCTION ParaBlobUtf8(pTexto IN CLOB) RETURN BLOB IS
    lBlob     BLOB;
    lDestino  INTEGER := 1;
    lOrigem   INTEGER := 1;
    lContexto INTEGER := DBMS_LOB.DEFAULT_LANG_CTX;
    lAviso    INTEGER;
    lCsid     NUMBER;
  BEGIN
    SELECT NLS_CHARSET_ID('AL32UTF8') INTO lCsid FROM DUAL;
    DBMS_LOB.CREATETEMPORARY(lBlob, TRUE);
    DBMS_LOB.CONVERTTOBLOB(lBlob, pTexto, DBMS_LOB.LOBMAXSIZE, lDestino, lOrigem,
                           lCsid, lContexto, lAviso);
    RETURN lBlob;
  END ParaBlobUtf8;

  -- Inclui um tipo de artefato
  PROCEDURE Incluir(pId NUMBER, pObjeto VARCHAR2, pDominio VARCHAR2, pFormato VARCHAR2,
                    pTipo VARCHAR2, pArmazenamento VARCHAR2, pContrato CLOB) IS
    -- Converte o contrato em PL/SQL, pois funcao local nao pode ser chamada no SQL
    lContrato BLOB := ParaBlobUtf8(pContrato);
  BEGIN
    INSERT INTO ML_LIBRARY_ARTIFACT (
      ID_ML_LIBRARY_ARTIFACT, ARTIFACT_OBJECT, ARTIFACT_DOMAIN, ARTIFACT_FORMAT,
      ARTIFACT_TYPE, ARTIFACT_STORAGE, ARTIFACT_CONTRACT
    ) VALUES (
      pId, pObjeto, pDominio, pFormato, pTipo, pArmazenamento, lContrato
    );
  END Incluir;
BEGIN
  -- LOG_PIPELINE_ENVIRONMENT
  Incluir(1, 'LOG_PIPELINE_ENVIRONMENT', 'AUDIT', 'JSON', 'DOCUMENT', 'JSON', q'~{
  "$schema": "urn:predictive-factory:schemas:artifact-contract:compound:v2",
  "$id": "urn:predictive-factory:schemas:artifact-contract:log-pipeline-environment:v1",
  "title": "log_pipeline_environment_contract",
  "description": "Contrato de artefato para o ambiente de execução do pipeline em R, capturado via sessioninfo::session_info() (pacote sessioninfo 1.2.4).",
  "charset_and_language": {
    "encoding": "UTF-8",
    "document_language": "pt_BR",
    "terminology_language": "en_US",
    "rule": "O documento é codificado em UTF-8 e redigido em pt_BR, mantendo os termos técnicos preferenciais e verbetes do vocabulário em en_US conforme a organização do conhecimento do projeto."
  },
  "naming_convention": {
    "own_keys_case": "snake_case",
    "rule": "Todas as chaves próprias do contrato utilizam snake_case; chaves exigidas por padrões externos mantêm sua grafia literal."
  },
  "editorial_style": {
    "tone": [
      "formal",
      "impersonal",
      "technical",
      "didactic"
    ],
    "rule": "A redação textual e descritiva do contrato e de sua documentação associada mantém registro formal, impessoal, técnico e didático."
  },
  "normative_and_scientific_alignment": {
    "alignment_purpose": "international_standards_and_scientific_literature_alignment",
    "standards_and_specifications": [
      {
        "code": "ECMA-424 / CycloneDX 1.6",
        "title": "Bill of Materials (BOM) Standard",
        "issuer": "Ecma International / OWASP",
        "domain_role": "software_and_ml_bom",
        "uri": "https://ecma-international.org/publications-and-standards/standards/ecma-424/"
      }
    ],
    "knowledge_organization_layers": {
      "conceptual_layer": {
        "bfo_entity_category": "continuant_information_artifact",
        "skos_concept_scheme": "urn:predictive-factory:skos:execution-environment",
        "taxonomy_path": [
          "execution_environment",
          "session_info",
          "r_runtime"
        ]
      },
      "terminological_layer": {
        "preferred_term": "session_info",
        "controlled_vocabulary_ref": "urn:predictive-factory:vocab:r-environment",
        "glossary_entry_id": "log_pipeline_environment"
      },
      "implementation_layer": {
        "nomenclature_convention": "snake_case_contract_and_uppercase_sql_identifiers",
        "data_dictionary_ref": "urn:predictive-factory:dd:log-pipeline-environment",
        "data_catalog_ref": "urn:predictive-factory:dc:execution-environment"
      }
    },
    "scientific_references": [
      {
        "citation_key": "landau2021",
        "authors": "Landau, W. M.",
        "year": 2021,
        "title": "The targets R Package: a Dynamic Make-like Function-Oriented Pipeline Toolkit for Reproducibility and High-Performance Computing",
        "venue_or_doi": "https://doi.org/10.21105/joss.02959"
      }
    ]
  },
  "contract_identity": {
    "contract_id": "019ad420-0000-7000-8000-000000000006",
    "contract_version": "1.0.0",
    "artifact_id": "019ad420-0000-7000-8000-000000000106",
    "artifact_version": "1.0.0",
    "artifact_kind": "execution_environment",
    "created_at": "2026-11-30T01:29:00-03:00",
    "dcat_distribution": {
      "media_type": "application/json",
      "storage_format": "JSON",
      "uri_or_table": "urn:predictive-factory:artifacts:log_pipeline_environment"
    }
  },
  "governance_dama": {
    "business_and_semantic_metadata": {
      "domain_name": "predictive_analytics",
      "function_family": "Execution Logging",
      "iso11179_data_element_concept": "r_session_info_snapshot",
      "semantic_description": "Instantâneo da sessão R e dos pacotes carregados/instalados capturado via sessioninfo::session_info()."
    },
    "technical_metadata": {
      "serialization_standard": "JSON Schema Draft 2020-12",
      "encoding": "UTF-8",
      "physical_schema_ref": "urn:predictive-factory:schemas:artifact-contract:log-pipeline-environment:v1",
      "storage_engine": "R / Oracle / DuckDB"
    },
    "operational_metadata": {
      "pipeline_orchestrator": "targets",
      "node_name": "log_pipeline_environment",
      "lifecycle_stage_iso5338": "continuous_monitoring"
    }
  },
  "generating_tool": {
    "tool_name": "sessioninfo",
    "tool_ecosystem": "R",
    "tool_version": "runtime",
    "generation_role": "telemetry_generation",
    "citation_extraction_command": "citation(\"sessioninfo\")",
    "bibtex_json": [
      {
        "entry_type": "Manual",
        "citation_key": "sessioninfo",
        "fields": {
          "title": "sessioninfo: R Session Information",
          "author": "Gábor Csárdi and Hadley Wickham and Winston Chang and Lionel Henry and Thomas Lin Pedersen",
          "year": "2026",
          "url": "https://CRAN.R-project.org/package=sessioninfo"
        }
      }
    ]
  },
  "artifact_payload_contract": {
    "payload_schema": {
      "$schema": "https://json-schema.org/draft/2020-12/schema",
      "type": "object",
      "required": [
        "platform",
        "packages"
      ],
      "additionalProperties": true,
      "properties": {
        "platform": {
          "type": "object"
        },
        "packages": {
          "type": "array",
          "items": {
            "type": "object"
          }
        }
      }
    },
    "payload_location": {
      "mode": "embedded"
    }
  }
}~');

  -- LOG_PIPELINE_MANIFEST
  Incluir(2, 'LOG_PIPELINE_MANIFEST', 'AUDIT', 'JSON', 'TABLE', 'JSON', q'~{
  "$schema": "urn:predictive-factory:schemas:artifact-contract:compound:v2",
  "$id": "urn:predictive-factory:schemas:artifact-contract:log-pipeline-manifest:v1",
  "title": "log_pipeline_manifest_contract",
  "description": "Contrato de artefato para o manifesto do pipeline, com o nome, o comando e o padrão de ramificação de cada node, obtido por targets::tar_manifest() ao final da execução do pipeline.",
  "charset_and_language": {
    "encoding": "UTF-8",
    "document_language": "pt_BR",
    "terminology_language": "en_US",
    "rule": "O documento é codificado em UTF-8 e redigido em pt_BR, mantendo os termos técnicos preferenciais e verbetes do vocabulário em en_US conforme a organização do conhecimento do projeto."
  },
  "naming_convention": {
    "own_keys_case": "snake_case",
    "rule": "Todas as chaves próprias do contrato utilizam snake_case; chaves exigidas por padrões externos mantêm sua grafia literal."
  },
  "editorial_style": {
    "tone": [
      "formal",
      "impersonal",
      "technical",
      "didactic"
    ],
    "rule": "A redação textual e descritiva do contrato e de sua documentação associada mantém registro formal, impessoal, técnico e didático."
  },
  "normative_and_scientific_alignment": {
    "alignment_purpose": "international_standards_and_scientific_literature_alignment",
    "standards_and_specifications": [
      {
        "code": "ISO/IEC 5338:2023",
        "title": "Information technology — Artificial intelligence — AI system life cycle processes",
        "issuer": "ISO/IEC JTC 1/SC 42",
        "domain_role": "ai_and_ml_lifecycle",
        "uri": "https://www.iso.org/standard/81118.html"
      }
    ],
    "knowledge_organization_layers": {
      "conceptual_layer": {
        "bfo_entity_category": "continuant_information_artifact",
        "skos_concept_scheme": "urn:predictive-factory:skos:pipeline-registry",
        "taxonomy_path": [
          "pipeline_registry",
          "targets",
          "pipeline_manifest"
        ]
      },
      "terminological_layer": {
        "preferred_term": "pipeline_manifest",
        "controlled_vocabulary_ref": "urn:predictive-factory:vocab:targets",
        "glossary_entry_id": "log_pipeline_manifest"
      },
      "implementation_layer": {
        "nomenclature_convention": "snake_case_contract_and_uppercase_sql_identifiers",
        "data_dictionary_ref": "urn:predictive-factory:dd:log-pipeline-manifest",
        "data_catalog_ref": "urn:predictive-factory:dc:pipeline-registry"
      }
    },
    "scientific_references": [
      {
        "citation_key": "landau2021",
        "authors": "Landau, W. M.",
        "year": 2021,
        "title": "The targets R Package: a Dynamic Make-like Function-Oriented Pipeline Toolkit for Reproducibility and High-Performance Computing",
        "venue_or_doi": "https://doi.org/10.21105/joss.02959"
      }
    ]
  },
  "contract_identity": {
    "contract_id": "019ad420-0000-7000-8000-000000000007",
    "contract_version": "1.0.0",
    "artifact_id": "019ad420-0000-7000-8000-000000000107",
    "artifact_version": "1.0.0",
    "artifact_kind": "pipeline_registry",
    "created_at": "2026-11-30T01:29:00-03:00",
    "dcat_distribution": {
      "media_type": "application/json",
      "storage_format": "JSON",
      "uri_or_table": "urn:predictive-factory:artifacts:log_pipeline_manifest"
    }
  },
  "governance_dama": {
    "business_and_semantic_metadata": {
      "domain_name": "predictive_analytics",
      "function_family": "Pipeline Orchestration",
      "iso11179_data_element_concept": "targets_pipeline_manifest",
      "semantic_description": "O manifesto do pipeline, com o nome, o comando e o padrão de ramificação de cada node."
    },
    "technical_metadata": {
      "serialization_standard": "JSON Schema Draft 2020-12",
      "encoding": "UTF-8",
      "physical_schema_ref": "urn:predictive-factory:schemas:artifact-contract:log-pipeline-manifest:v1",
      "storage_engine": "R / Oracle / DuckDB"
    },
    "operational_metadata": {
      "pipeline_orchestrator": "targets",
      "node_name": "log_pipeline_manifest",
      "lifecycle_stage_iso5338": "continuous_monitoring"
    }
  },
  "generating_tool": {
    "tool_name": "targets",
    "tool_ecosystem": "R",
    "tool_version": "runtime",
    "generation_role": "pipeline_orchestration",
    "citation_extraction_command": "citation(\"targets\")"
  },
  "artifact_payload_contract": {
    "payload_schema": {
      "$schema": "https://json-schema.org/draft/2020-12/schema",
      "type": "array",
      "items": {
        "type": "object",
        "required": [
          "name"
        ],
        "additionalProperties": true,
        "properties": {
          "name": {
            "type": "string"
          },
          "command": {
            "type": [
              "string",
              "null"
            ]
          },
          "pattern": {
            "type": [
              "string",
              "null"
            ]
          },
          "description": {
            "type": [
              "string",
              "null"
            ]
          }
        }
      }
    },
    "payload_location": {
      "mode": "embedded"
    }
  }
}~');

  -- LOG_PIPELINE_METADATA
  Incluir(3, 'LOG_PIPELINE_METADATA', 'AUDIT', 'JSON', 'TABLE', 'JSON', q'~{
  "$schema": "urn:predictive-factory:schemas:artifact-contract:compound:v2",
  "$id": "urn:predictive-factory:schemas:artifact-contract:log-pipeline-metadata:v1",
  "title": "log_pipeline_metadata_contract",
  "description": "Contrato de artefato para os metadados de cada node executado, com tipo, hashes de dados e de comando, tempo de execução, tamanho, avisos e erros, obtido por targets::tar_meta() ao final da execução do pipeline.",
  "charset_and_language": {
    "encoding": "UTF-8",
    "document_language": "pt_BR",
    "terminology_language": "en_US",
    "rule": "O documento é codificado em UTF-8 e redigido em pt_BR, mantendo os termos técnicos preferenciais e verbetes do vocabulário em en_US conforme a organização do conhecimento do projeto."
  },
  "naming_convention": {
    "own_keys_case": "snake_case",
    "rule": "Todas as chaves próprias do contrato utilizam snake_case; chaves exigidas por padrões externos mantêm sua grafia literal."
  },
  "editorial_style": {
    "tone": [
      "formal",
      "impersonal",
      "technical",
      "didactic"
    ],
    "rule": "A redação textual e descritiva do contrato e de sua documentação associada mantém registro formal, impessoal, técnico e didático."
  },
  "normative_and_scientific_alignment": {
    "alignment_purpose": "international_standards_and_scientific_literature_alignment",
    "standards_and_specifications": [
      {
        "code": "ISO/IEC 5338:2023",
        "title": "Information technology — Artificial intelligence — AI system life cycle processes",
        "issuer": "ISO/IEC JTC 1/SC 42",
        "domain_role": "ai_and_ml_lifecycle",
        "uri": "https://www.iso.org/standard/81118.html"
      }
    ],
    "knowledge_organization_layers": {
      "conceptual_layer": {
        "bfo_entity_category": "continuant_information_artifact",
        "skos_concept_scheme": "urn:predictive-factory:skos:pipeline-registry",
        "taxonomy_path": [
          "pipeline_registry",
          "targets",
          "pipeline_metadata"
        ]
      },
      "terminological_layer": {
        "preferred_term": "pipeline_metadata",
        "controlled_vocabulary_ref": "urn:predictive-factory:vocab:targets",
        "glossary_entry_id": "log_pipeline_metadata"
      },
      "implementation_layer": {
        "nomenclature_convention": "snake_case_contract_and_uppercase_sql_identifiers",
        "data_dictionary_ref": "urn:predictive-factory:dd:log-pipeline-metadata",
        "data_catalog_ref": "urn:predictive-factory:dc:pipeline-registry"
      }
    },
    "scientific_references": [
      {
        "citation_key": "landau2021",
        "authors": "Landau, W. M.",
        "year": 2021,
        "title": "The targets R Package: a Dynamic Make-like Function-Oriented Pipeline Toolkit for Reproducibility and High-Performance Computing",
        "venue_or_doi": "https://doi.org/10.21105/joss.02959"
      }
    ]
  },
  "contract_identity": {
    "contract_id": "019ad420-0000-7000-8000-000000000008",
    "contract_version": "1.0.0",
    "artifact_id": "019ad420-0000-7000-8000-000000000108",
    "artifact_version": "1.0.0",
    "artifact_kind": "pipeline_registry",
    "created_at": "2026-11-30T01:29:00-03:00",
    "dcat_distribution": {
      "media_type": "application/json",
      "storage_format": "JSON",
      "uri_or_table": "urn:predictive-factory:artifacts:log_pipeline_metadata"
    }
  },
  "governance_dama": {
    "business_and_semantic_metadata": {
      "domain_name": "predictive_analytics",
      "function_family": "Pipeline Orchestration",
      "iso11179_data_element_concept": "targets_pipeline_metadata",
      "semantic_description": "Os metadados de cada node executado, com tipo, hashes de dados e de comando, tempo de execução, tamanho, avisos e erros."
    },
    "technical_metadata": {
      "serialization_standard": "JSON Schema Draft 2020-12",
      "encoding": "UTF-8",
      "physical_schema_ref": "urn:predictive-factory:schemas:artifact-contract:log-pipeline-metadata:v1",
      "storage_engine": "R / Oracle / DuckDB"
    },
    "operational_metadata": {
      "pipeline_orchestrator": "targets",
      "node_name": "log_pipeline_metadata",
      "lifecycle_stage_iso5338": "continuous_monitoring"
    }
  },
  "generating_tool": {
    "tool_name": "targets",
    "tool_ecosystem": "R",
    "tool_version": "runtime",
    "generation_role": "pipeline_orchestration",
    "citation_extraction_command": "citation(\"targets\")"
  },
  "artifact_payload_contract": {
    "payload_schema": {
      "$schema": "https://json-schema.org/draft/2020-12/schema",
      "type": "array",
      "items": {
        "type": "object",
        "required": [
          "name"
        ],
        "additionalProperties": true,
        "properties": {
          "name": {
            "type": "string"
          },
          "type": {
            "type": [
              "string",
              "null"
            ]
          },
          "data": {
            "type": [
              "string",
              "null"
            ]
          },
          "command": {
            "type": [
              "string",
              "null"
            ]
          },
          "depend": {
            "type": [
              "string",
              "null"
            ]
          },
          "seed": {
            "type": [
              "number",
              "null"
            ]
          },
          "path": {},
          "time": {
            "type": [
              "string",
              "null"
            ]
          },
          "size": {
            "type": [
              "string",
              "null"
            ]
          },
          "bytes": {
            "type": [
              "number",
              "null"
            ]
          },
          "format": {
            "type": [
              "string",
              "null"
            ]
          },
          "repository": {
            "type": [
              "string",
              "null"
            ]
          },
          "iteration": {
            "type": [
              "string",
              "null"
            ]
          },
          "parent": {
            "type": [
              "string",
              "null"
            ]
          },
          "children": {},
          "seconds": {
            "type": [
              "number",
              "null"
            ]
          },
          "warnings": {
            "type": [
              "string",
              "null"
            ]
          },
          "error": {
            "type": [
              "string",
              "null"
            ]
          }
        }
      }
    },
    "payload_location": {
      "mode": "embedded"
    }
  }
}~');

  -- LOG_PIPELINE_PROGRESS
  Incluir(4, 'LOG_PIPELINE_PROGRESS', 'AUDIT', 'JSON', 'TABLE', 'JSON', q'~{
  "$schema": "urn:predictive-factory:schemas:artifact-contract:compound:v2",
  "$id": "urn:predictive-factory:schemas:artifact-contract:log-pipeline-progress:v1",
  "title": "log_pipeline_progress_contract",
  "description": "Contrato de artefato para a situação de cada node na última execução do pipeline (despachado, concluído, ignorado, com erro ou cancelado), obtido por targets::tar_progress() ao final da execução do pipeline.",
  "charset_and_language": {
    "encoding": "UTF-8",
    "document_language": "pt_BR",
    "terminology_language": "en_US",
    "rule": "O documento é codificado em UTF-8 e redigido em pt_BR, mantendo os termos técnicos preferenciais e verbetes do vocabulário em en_US conforme a organização do conhecimento do projeto."
  },
  "naming_convention": {
    "own_keys_case": "snake_case",
    "rule": "Todas as chaves próprias do contrato utilizam snake_case; chaves exigidas por padrões externos mantêm sua grafia literal."
  },
  "editorial_style": {
    "tone": [
      "formal",
      "impersonal",
      "technical",
      "didactic"
    ],
    "rule": "A redação textual e descritiva do contrato e de sua documentação associada mantém registro formal, impessoal, técnico e didático."
  },
  "normative_and_scientific_alignment": {
    "alignment_purpose": "international_standards_and_scientific_literature_alignment",
    "standards_and_specifications": [
      {
        "code": "ISO/IEC 5338:2023",
        "title": "Information technology — Artificial intelligence — AI system life cycle processes",
        "issuer": "ISO/IEC JTC 1/SC 42",
        "domain_role": "ai_and_ml_lifecycle",
        "uri": "https://www.iso.org/standard/81118.html"
      }
    ],
    "knowledge_organization_layers": {
      "conceptual_layer": {
        "bfo_entity_category": "continuant_information_artifact",
        "skos_concept_scheme": "urn:predictive-factory:skos:pipeline-registry",
        "taxonomy_path": [
          "pipeline_registry",
          "targets",
          "pipeline_progress"
        ]
      },
      "terminological_layer": {
        "preferred_term": "pipeline_progress",
        "controlled_vocabulary_ref": "urn:predictive-factory:vocab:targets",
        "glossary_entry_id": "log_pipeline_progress"
      },
      "implementation_layer": {
        "nomenclature_convention": "snake_case_contract_and_uppercase_sql_identifiers",
        "data_dictionary_ref": "urn:predictive-factory:dd:log-pipeline-progress",
        "data_catalog_ref": "urn:predictive-factory:dc:pipeline-registry"
      }
    },
    "scientific_references": [
      {
        "citation_key": "landau2021",
        "authors": "Landau, W. M.",
        "year": 2021,
        "title": "The targets R Package: a Dynamic Make-like Function-Oriented Pipeline Toolkit for Reproducibility and High-Performance Computing",
        "venue_or_doi": "https://doi.org/10.21105/joss.02959"
      }
    ]
  },
  "contract_identity": {
    "contract_id": "019ad420-0000-7000-8000-000000000009",
    "contract_version": "1.0.0",
    "artifact_id": "019ad420-0000-7000-8000-000000000109",
    "artifact_version": "1.0.0",
    "artifact_kind": "pipeline_registry",
    "created_at": "2026-11-30T01:29:00-03:00",
    "dcat_distribution": {
      "media_type": "application/json",
      "storage_format": "JSON",
      "uri_or_table": "urn:predictive-factory:artifacts:log_pipeline_progress"
    }
  },
  "governance_dama": {
    "business_and_semantic_metadata": {
      "domain_name": "predictive_analytics",
      "function_family": "Pipeline Orchestration",
      "iso11179_data_element_concept": "targets_pipeline_progress",
      "semantic_description": "A situação de cada node na última execução do pipeline (despachado, concluído, ignorado, com erro ou cancelado)."
    },
    "technical_metadata": {
      "serialization_standard": "JSON Schema Draft 2020-12",
      "encoding": "UTF-8",
      "physical_schema_ref": "urn:predictive-factory:schemas:artifact-contract:log-pipeline-progress:v1",
      "storage_engine": "R / Oracle / DuckDB"
    },
    "operational_metadata": {
      "pipeline_orchestrator": "targets",
      "node_name": "log_pipeline_progress",
      "lifecycle_stage_iso5338": "continuous_monitoring"
    }
  },
  "generating_tool": {
    "tool_name": "targets",
    "tool_ecosystem": "R",
    "tool_version": "runtime",
    "generation_role": "pipeline_orchestration",
    "citation_extraction_command": "citation(\"targets\")"
  },
  "artifact_payload_contract": {
    "payload_schema": {
      "$schema": "https://json-schema.org/draft/2020-12/schema",
      "type": "array",
      "items": {
        "type": "object",
        "required": [
          "name"
        ],
        "additionalProperties": true,
        "properties": {
          "name": {
            "type": "string"
          },
          "type": {
            "type": [
              "string",
              "null"
            ]
          },
          "parent": {
            "type": [
              "string",
              "null"
            ]
          },
          "branches": {
            "type": [
              "number",
              "null"
            ]
          },
          "progress": {
            "type": "string",
            "enum": [
              "dispatched",
              "completed",
              "skipped",
              "errored",
              "canceled"
            ]
          }
        }
      }
    },
    "payload_location": {
      "mode": "embedded"
    }
  }
}~');

  -- LOG_NODE_RUN_TELEMETRY
  Incluir(5, 'LOG_NODE_RUN_TELEMETRY', 'AUDIT', 'JSON', 'TABLE', 'JSON', q'~{
  "$schema": "urn:predictive-factory:schemas:artifact-contract:compound:v2",
  "$id": "urn:predictive-factory:schemas:artifact-contract:log-node-run-telemetry:v1",
  "title": "log_node_run_telemetry_contract",
  "description": "Contrato de artefato para a telemetria de hardware da execução de um node, registrada pelo pacote R autometric e iniciada por LogNodeRunTelemetry().",
  "charset_and_language": {
    "encoding": "UTF-8",
    "document_language": "pt_BR",
    "terminology_language": "en_US",
    "rule": "O documento é codificado em UTF-8 e redigido em pt_BR, mantendo os termos técnicos preferenciais e verbetes do vocabulário em en_US conforme a organização do conhecimento do projeto."
  },
  "naming_convention": {
    "own_keys_case": "snake_case",
    "rule": "Todas as chaves próprias do contrato utilizam snake_case; chaves exigidas por padrões externos mantêm sua grafia literal."
  },
  "editorial_style": {
    "tone": [
      "formal",
      "impersonal",
      "technical",
      "didactic"
    ],
    "rule": "A redação textual e descritiva do contrato e de sua documentação associada mantém registro formal, impessoal, técnico e didático."
  },
  "normative_and_scientific_alignment": {
    "alignment_purpose": "international_standards_and_scientific_literature_alignment",
    "standards_and_specifications": [
      {
        "code": "ISO/IEC 21838-2:2021",
        "title": "Information technology — Top-level ontologies (TLO) — Part 2: Basic Formal Ontology (BFO)",
        "issuer": "ISO/IEC JTC 1/SC 32",
        "domain_role": "top_level_ontology",
        "uri": "https://www.iso.org/standard/74572.html"
      }
    ],
    "knowledge_organization_layers": {
      "conceptual_layer": {
        "bfo_entity_category": "continuant_information_artifact",
        "skos_concept_scheme": "urn:predictive-factory:skos:execution-telemetry",
        "taxonomy_path": [
          "execution_environment",
          "telemetry_log",
          "autometric"
        ]
      },
      "terminological_layer": {
        "preferred_term": "execution_telemetry_log",
        "controlled_vocabulary_ref": "urn:predictive-factory:vocab:telemetry",
        "glossary_entry_id": "log_node_run_telemetry"
      },
      "implementation_layer": {
        "nomenclature_convention": "snake_case_contract_and_uppercase_sql_identifiers",
        "data_dictionary_ref": "urn:predictive-factory:dd:log-node-run-telemetry",
        "data_catalog_ref": "urn:predictive-factory:dc:execution-telemetry"
      }
    },
    "scientific_references": [
      {
        "citation_key": "landau2021",
        "authors": "Landau, W. M.",
        "year": 2021,
        "title": "The targets R Package: a Dynamic Make-like Function-Oriented Pipeline Toolkit for Reproducibility and High-Performance Computing",
        "venue_or_doi": "https://doi.org/10.21105/joss.02959"
      }
    ]
  },
  "contract_identity": {
    "contract_id": "019ad420-0000-7000-8000-000000000005",
    "contract_version": "1.0.0",
    "artifact_id": "019ad420-0000-7000-8000-000000000105",
    "artifact_version": "1.0.0",
    "artifact_kind": "execution_environment",
    "created_at": "2026-11-30T01:29:00-03:00",
    "dcat_distribution": {
      "media_type": "application/json",
      "storage_format": "JSON",
      "uri_or_table": "urn:predictive-factory:artifacts:log_node_run_telemetry"
    }
  },
  "governance_dama": {
    "business_and_semantic_metadata": {
      "domain_name": "predictive_analytics",
      "function_family": "Execution Logging",
      "iso11179_data_element_concept": "runtime_telemetry_log_autometric",
      "semantic_description": "Registro estruturado de telemetria de execução produzido pelo pacote R autometric, associado à solicitação da aplicação e à respectiva entrada BibTeX."
    },
    "technical_metadata": {
      "serialization_standard": "JSON Schema Draft 2020-12",
      "encoding": "UTF-8",
      "physical_schema_ref": "urn:predictive-factory:schemas:artifact-contract:log-node-run-telemetry:v1",
      "storage_engine": "R / Oracle / DuckDB"
    },
    "operational_metadata": {
      "pipeline_orchestrator": "targets",
      "node_name": "log_node_run_telemetry",
      "lifecycle_stage_iso5338": "continuous_monitoring"
    }
  },
  "generating_tool": {
    "tool_name": "autometric",
    "tool_ecosystem": "R",
    "tool_version": "runtime",
    "generation_role": "telemetry_generation",
    "citation_extraction_command": "citation(\"autometric\")",
    "bibtex_json": [
      {
        "entry_type": "Manual",
        "citation_key": "autometric",
        "fields": {
          "title": "autometric: Runtime Telemetry for R Workflows",
          "author": "João B. G. de Brito",
          "year": "2026"
        }
      }
    ]
  },
  "artifact_payload_contract": {
    "payload_schema": {
      "$schema": "https://json-schema.org/draft/2020-12/schema",
      "type": "object",
      "required": [
        "timestamp",
        "metrics"
      ],
      "additionalProperties": true,
      "properties": {
        "timestamp": {
          "type": "string",
          "format": "date-time"
        },
        "metrics": {
          "type": "object"
        }
      }
    },
    "payload_location": {
      "mode": "embedded"
    }
  }
}~');

  -- TUNE_MODEL_XGBOOST_BINARY_LOGISTIC
  Incluir(6, 'TUNE_MODEL_XGBOOST_BINARY_LOGISTIC', 'MODEL', 'JSON', 'TABLE', 'JSON', q'~{
  "$schema": "urn:predictive-factory:schemas:artifact-contract:compound:v2",
  "$id": "urn:predictive-factory:schemas:artifact-contract:tune-model-xgboost-binary-logistic:v1",
  "title": "tune_model_xgboost_binary_logistic_contract",
  "description": "Contrato de artefato para os candidatos da otimização bayesiana de hiperparâmetros (rBayesianOptimization 1.2.2) do XGBoost com objetivo binary:logistic, produzidos por TuneModel(), incluindo o nó best com a configuração selecionada.",
  "charset_and_language": {
    "encoding": "UTF-8",
    "document_language": "pt_BR",
    "terminology_language": "en_US",
    "rule": "O documento é codificado em UTF-8 e redigido em pt_BR, mantendo os termos técnicos preferenciais e verbetes do vocabulário em en_US conforme a organização do conhecimento do projeto."
  },
  "naming_convention": {
    "own_keys_case": "snake_case",
    "rule": "Todas as chaves próprias do contrato utilizam snake_case; chaves exigidas por padrões externos mantêm sua grafia literal."
  },
  "editorial_style": {
    "tone": [
      "formal",
      "impersonal",
      "technical",
      "didactic"
    ],
    "rule": "A redação textual e descritiva do contrato e de sua documentação associada mantém registro formal, impessoal, técnico e didático."
  },
  "normative_and_scientific_alignment": {
    "alignment_purpose": "international_standards_and_scientific_literature_alignment",
    "standards_and_specifications": [
      {
        "code": "ISO/IEC 5338:2023",
        "title": "Information technology — Artificial intelligence — AI system life cycle processes",
        "issuer": "ISO/IEC JTC 1/SC 42",
        "domain_role": "ai_and_ml_lifecycle",
        "uri": "https://www.iso.org/standard/81118.html"
      }
    ],
    "knowledge_organization_layers": {
      "conceptual_layer": {
        "bfo_entity_category": "continuant_information_artifact",
        "skos_concept_scheme": "urn:predictive-factory:skos:hyperparameter-tuning",
        "taxonomy_path": [
          "predictive_model",
          "binary_classification",
          "hyperparameter_history"
        ]
      },
      "terminological_layer": {
        "preferred_term": "hyperparameter_tuning_candidate",
        "controlled_vocabulary_ref": "urn:predictive-factory:vocab:xgboost",
        "glossary_entry_id": "tune_model_xgboost_binary_logistic"
      },
      "implementation_layer": {
        "nomenclature_convention": "snake_case_contract_and_uppercase_sql_identifiers",
        "data_dictionary_ref": "urn:predictive-factory:dd:tune-model-xgboost-binary-logistic",
        "data_catalog_ref": "urn:predictive-factory:dc:ml-library-method"
      }
    },
    "scientific_references": [
      {
        "citation_key": "chen2016",
        "authors": "Chen, T.; Guestrin, C.",
        "year": 2016,
        "title": "XGBoost: A Scalable Tree Boosting System",
        "venue_or_doi": "https://doi.org/10.1145/2939672.2939785"
      }
    ]
  },
  "contract_identity": {
    "contract_id": "019ad420-0000-7000-8000-000000000004",
    "contract_version": "1.0.0",
    "artifact_id": "019ad420-0000-7000-8000-000000000104",
    "artifact_version": "1.0.0",
    "artifact_kind": "hyperparameter_history",
    "created_at": "2026-11-30T01:29:00-03:00",
    "dcat_distribution": {
      "media_type": "application/json",
      "storage_format": "JSON",
      "uri_or_table": "urn:predictive-factory:artifacts:tune_model_xgboost_binary_logistic"
    }
  },
  "governance_dama": {
    "business_and_semantic_metadata": {
      "domain_name": "predictive_analytics",
      "function_family": "Hyperparameter Optimization",
      "iso11179_data_element_concept": "xgboost_binary_logistic_hyperparameter_candidates",
      "semantic_description": "Tabela de candidatos avaliados na otimização bayesiana para objective binary:logistic em XGBoost, acompanhada de nó BEST repetindo integralmente a configuração vencedora."
    },
    "technical_metadata": {
      "serialization_standard": "JSON Schema Draft 2020-12",
      "encoding": "UTF-8",
      "physical_schema_ref": "urn:predictive-factory:schemas:artifact-contract:tune-model-xgboost-binary-logistic:v1",
      "storage_engine": "R / Oracle / DuckDB"
    },
    "operational_metadata": {
      "pipeline_orchestrator": "targets",
      "node_name": "tune_model_xgboost_binary_logistic",
      "lifecycle_stage_iso5338": "model_training_and_tuning"
    }
  },
  "generating_tool": {
    "tool_name": "rBayesianOptimization",
    "tool_ecosystem": "R",
    "tool_version": "runtime",
    "generation_role": "model_training",
    "citation_extraction_command": "citation(\"rBayesianOptimization\")",
    "bibtex_json": [
      {
        "entry_type": "Manual",
        "citation_key": "rBayesianOptimization",
        "fields": {
          "title": "rBayesianOptimization: Bayesian Optimization of Hyperparameters",
          "author": "Yachen Yan",
          "year": "2025",
          "url": "https://CRAN.R-project.org/package=rBayesianOptimization"
        }
      }
    ]
  },
  "ml_library_method_references": [
    {
      "id_ml_library_method": 1,
      "method_name": "XGBOOST",
      "method_role": "modeling_algorithm"
    },
    {
      "id_ml_library_method": 7,
      "method_name": "BAYESIAN_OPTIMIZATION",
      "method_role": "optimization_method"
    }
  ],
  "artifact_payload_contract": {
    "payload_schema": {
      "$schema": "https://json-schema.org/draft/2020-12/schema",
      "type": "object",
      "required": [
        "candidates",
        "best"
      ],
      "additionalProperties": false,
      "properties": {
        "candidates": {
          "type": "array",
          "minItems": 1,
          "items": {
            "$ref": "#/$defs/xgboost_binary_logistic_hyperparameters"
          }
        },
        "best": {
          "$ref": "#/$defs/xgboost_binary_logistic_hyperparameters"
        }
      },
      "$defs": {
        "xgboost_binary_logistic_hyperparameters": {
          "type": "object",
          "required": [
            "objective",
            "eta",
            "max_depth",
            "min_child_weight",
            "subsample",
            "colsample_bytree",
            "gamma",
            "lambda",
            "alpha",
            "max_delta_step",
            "scale_pos_weight",
            "nrounds",
            "score"
          ],
          "additionalProperties": false,
          "properties": {
            "candidate_id": {
              "type": "integer",
              "minimum": 1
            },
            "objective": {
              "type": "string",
              "const": "binary:logistic"
            },
            "eta": {
              "type": "number",
              "minimum": 0,
              "maximum": 1
            },
            "max_depth": {
              "type": "integer",
              "minimum": 0
            },
            "min_child_weight": {
              "type": "number",
              "minimum": 0
            },
            "subsample": {
              "type": "number",
              "exclusiveMinimum": 0,
              "maximum": 1
            },
            "colsample_bytree": {
              "type": "number",
              "exclusiveMinimum": 0,
              "maximum": 1
            },
            "colsample_bylevel": {
              "type": "number",
              "exclusiveMinimum": 0,
              "maximum": 1
            },
            "colsample_bynode": {
              "type": "number",
              "exclusiveMinimum": 0,
              "maximum": 1
            },
            "gamma": {
              "type": "number",
              "minimum": 0
            },
            "lambda": {
              "type": "number",
              "minimum": 0
            },
            "alpha": {
              "type": "number",
              "minimum": 0
            },
            "max_delta_step": {
              "type": "number",
              "minimum": 0
            },
            "scale_pos_weight": {
              "type": "number",
              "minimum": 0
            },
            "nrounds": {
              "type": "integer",
              "minimum": 1
            },
            "score": {
              "type": "number"
            }
          }
        }
      }
    },
    "payload_location": {
      "mode": "embedded"
    }
  }
}~');

  -- FIT_MODEL_XGBOOST_BINARY_LOGISTIC
  Incluir(7, 'FIT_MODEL_XGBOOST_BINARY_LOGISTIC', 'MODEL', 'JSON', 'MODEL', 'RAW_COMPRESS', q'~{
  "$schema": "urn:predictive-factory:schemas:artifact-contract:compound:v2",
  "$id": "urn:predictive-factory:schemas:artifact-contract:fit-model-xgboost-binary-logistic:v1",
  "title": "fit_model_xgboost_binary_logistic_contract",
  "description": "Contrato de artefato para o modelo XGBoost ajustado por FitModelXGBoost() e serializado via xgb.save.raw(..., raw_format = \"json\"), gravado em ML_MODEL_ARTIFACT.CONTENT_RAW_COMPRESS (BLOB com compressão SecureFile).",
  "charset_and_language": {
    "encoding": "UTF-8",
    "document_language": "pt_BR",
    "terminology_language": "en_US",
    "rule": "O documento é codificado em UTF-8 e redigido em pt_BR, mantendo os termos técnicos preferenciais e verbetes do vocabulário em en_US conforme a organização do conhecimento do projeto."
  },
  "naming_convention": {
    "own_keys_case": "snake_case",
    "rule": "Todas as chaves próprias do contrato utilizam snake_case; chaves exigidas por padrões externos mantêm sua grafia literal."
  },
  "editorial_style": {
    "tone": [
      "formal",
      "impersonal",
      "technical",
      "didactic"
    ],
    "rule": "A redação textual e descritiva do contrato e de sua documentação associada mantém registro formal, impessoal, técnico e didático."
  },
  "normative_and_scientific_alignment": {
    "alignment_purpose": "international_standards_and_scientific_literature_alignment",
    "standards_and_specifications": [
      {
        "code": "ISO/IEC 23053:2022",
        "title": "Framework for Artificial Intelligence (AI) Systems Using Machine Learning (ML)",
        "issuer": "ISO/IEC JTC 1/SC 42",
        "domain_role": "ai_and_ml_lifecycle",
        "uri": "https://www.iso.org/standard/74438.html"
      }
    ],
    "knowledge_organization_layers": {
      "conceptual_layer": {
        "bfo_entity_category": "continuant_information_artifact",
        "skos_concept_scheme": "urn:predictive-factory:skos:predictive-model",
        "taxonomy_path": [
          "predictive_model",
          "binary_classification",
          "serialized_model_artifact"
        ]
      },
      "terminological_layer": {
        "preferred_term": "predictive_model",
        "controlled_vocabulary_ref": "urn:predictive-factory:vocab:xgboost",
        "glossary_entry_id": "fit_model_xgboost_binary_logistic"
      },
      "implementation_layer": {
        "nomenclature_convention": "snake_case_contract_and_uppercase_sql_identifiers",
        "data_dictionary_ref": "urn:predictive-factory:dd:fit-model-xgboost-binary-logistic",
        "data_catalog_ref": "urn:predictive-factory:dc:ml-library-method"
      }
    },
    "scientific_references": [
      {
        "citation_key": "chen2016",
        "authors": "Chen, T.; Guestrin, C.",
        "year": 2016,
        "title": "XGBoost: A Scalable Tree Boosting System",
        "venue_or_doi": "https://doi.org/10.1145/2939672.2939785"
      }
    ]
  },
  "contract_identity": {
    "contract_id": "019ad420-0000-7000-8000-000000000003",
    "contract_version": "1.0.0",
    "artifact_id": "019ad420-0000-7000-8000-000000000103",
    "artifact_version": "1.0.0",
    "artifact_kind": "predictive_model",
    "created_at": "2026-11-30T01:29:00-03:00",
    "dcat_distribution": {
      "media_type": "application/json",
      "storage_format": "JSON_BLOB",
      "uri_or_table": "ML_MODEL_ARTIFACT.CONTENT_RAW_COMPRESS"
    }
  },
  "governance_dama": {
    "business_and_semantic_metadata": {
      "domain_name": "predictive_analytics",
      "function_family": "Model Publication",
      "iso11179_data_element_concept": "serialized_xgboost_binary_classifier",
      "semantic_description": "Modelo XGBoost treinado, serializado em JSON via xgb.save.raw(..., raw_format = \"json\") e gravado em ML_MODEL_ARTIFACT.CONTENT_RAW_COMPRESS."
    },
    "technical_metadata": {
      "serialization_standard": "XGBoost JSON raw_format",
      "encoding": "UTF-8",
      "physical_schema_ref": "ML_MODEL_ARTIFACT.CONTENT_RAW_COMPRESS",
      "storage_engine": "Oracle Database 19c EE (BLOB)"
    },
    "operational_metadata": {
      "pipeline_orchestrator": "targets",
      "node_name": "fit_model_xgboost_binary_logistic",
      "lifecycle_stage_iso5338": "model_training_and_tuning"
    }
  },
  "generating_tool": {
    "tool_name": "xgboost",
    "tool_ecosystem": "R",
    "tool_version": "runtime",
    "generation_role": "model_training",
    "citation_extraction_command": "citation(\"xgboost\")",
    "bibtex_json": [
      {
        "entry_type": "Manual",
        "citation_key": "xgboost",
        "fields": {
          "title": "xgboost: Extreme Gradient Boosting",
          "author": "Tianqi Chen and Tong He and Michael Benesty and Vadim Khotilovich and Yuan Tang and Hyunsu Cho and Kailong Chen and Rory Mitchell and Ignacio Cano and Tianyi Zhou and Mu Li and Junyuan Xie and Min Lin and Yifeng Geng and Yutian Li and Jiaming Yuan and David Cortes",
          "year": "2026",
          "url": "https://CRAN.R-project.org/package=xgboost"
        }
      }
    ]
  },
  "ml_library_method_references": [
    {
      "id_ml_library_method": 1,
      "method_name": "XGBOOST",
      "method_role": "modeling_algorithm"
    }
  ],
  "artifact_payload_contract": {
    "payload_schema": {
      "$schema": "https://json-schema.org/draft/2020-12/schema",
      "type": "object",
      "required": [
        "table_name",
        "blob_column",
        "raw_format",
        "sha256_raw_bytes"
      ],
      "additionalProperties": false,
      "properties": {
        "table_name": {
          "type": "string",
          "const": "ML_MODEL_ARTIFACT"
        },
        "blob_column": {
          "type": "string",
          "const": "CONTENT_RAW_COMPRESS"
        },
        "blob_data_type": {
          "type": "string",
          "const": "BLOB"
        },
        "raw_format": {
          "type": "string",
          "const": "json"
        },
        "sha256_raw_bytes": {
          "type": "string",
          "pattern": "^[a-f0-9]{64}$"
        },
        "byte_length": {
          "type": "integer",
          "minimum": 1
        }
      }
    },
    "payload_location": {
      "mode": "database_blob",
      "uri_or_column": "ML_MODEL_ARTIFACT.CONTENT_RAW_COMPRESS"
    }
  }
}~');

  -- EVALUATE_MODEL_PERFORMANCE_BINARY
  Incluir(8, 'EVALUATE_MODEL_PERFORMANCE_BINARY', 'MODEL', 'JSON', 'TABLE', 'JSON', q'~{
  "$schema": "urn:predictive-factory:schemas:artifact-contract:compound:v2",
  "$id": "urn:predictive-factory:schemas:artifact-contract:evaluate-model-performance-binary:v1",
  "title": "evaluate_model_performance_binary_contract",
  "description": "Contrato de artefato para as métricas de desempenho em classificação binária (PR_AUC, ROC_AUC, SENSITIVITY, SPECIFICITY e ACCURACY) com limiar 0.5, produzidas por EvaluateModel() com yardstick 1.1.3.",
  "charset_and_language": {
    "encoding": "UTF-8",
    "document_language": "pt_BR",
    "terminology_language": "en_US",
    "rule": "O documento é codificado em UTF-8 e redigido em pt_BR, mantendo os termos técnicos preferenciais e verbetes do vocabulário em en_US conforme a organização do conhecimento do projeto."
  },
  "naming_convention": {
    "own_keys_case": "snake_case",
    "rule": "Todas as chaves próprias do contrato utilizam snake_case; chaves exigidas por padrões externos mantêm sua grafia literal."
  },
  "editorial_style": {
    "tone": [
      "formal",
      "impersonal",
      "technical",
      "didactic"
    ],
    "rule": "A redação textual e descritiva do contrato e de sua documentação associada mantém registro formal, impessoal, técnico e didático."
  },
  "normative_and_scientific_alignment": {
    "alignment_purpose": "international_standards_and_scientific_literature_alignment",
    "standards_and_specifications": [
      {
        "code": "ISO/IEC 11179-3:2023",
        "title": "Information technology — Metadata registries (MDR) — Part 3: Metamodel for registry common facilities",
        "issuer": "ISO/IEC JTC 1/SC 32",
        "domain_role": "metadata_registry_and_naming",
        "uri": "https://www.iso.org/standard/78915.html"
      },
      {
        "code": "ISO/IEC 23053:2022",
        "title": "Framework for Artificial Intelligence (AI) Systems Using Machine Learning (ML)",
        "issuer": "ISO/IEC JTC 1/SC 42",
        "domain_role": "ai_and_ml_lifecycle",
        "uri": "https://www.iso.org/standard/74438.html"
      }
    ],
    "knowledge_organization_layers": {
      "conceptual_layer": {
        "bfo_entity_category": "continuant_information_artifact",
        "skos_concept_scheme": "urn:predictive-factory:skos:model-evaluation",
        "taxonomy_path": [
          "predictive_model",
          "binary_classification",
          "performance_evaluation"
        ]
      },
      "terminological_layer": {
        "preferred_term": "binary_classification_performance_metric",
        "controlled_vocabulary_ref": "urn:predictive-factory:vocab:ml-metrics",
        "glossary_entry_id": "evaluate_model_performance_binary"
      },
      "implementation_layer": {
        "nomenclature_convention": "snake_case_contract_and_uppercase_sql_identifiers",
        "data_dictionary_ref": "urn:predictive-factory:dd:evaluate-model-performance-binary",
        "data_catalog_ref": "urn:predictive-factory:dc:ml-library-method"
      }
    },
    "scientific_references": [
      {
        "citation_key": "brito2024",
        "authors": "Brito, J. B. G. et al.",
        "year": 2024,
        "title": "A Framework to Improve Churn Prediction Performance in Retail Banking",
        "venue_or_doi": "https://doi.org/10.1186/s40854-023-00558-3"
      }
    ]
  },
  "contract_identity": {
    "contract_id": "019ad420-0000-7000-8000-000000000001",
    "contract_version": "1.0.0",
    "artifact_id": "019ad420-0000-7000-8000-000000000101",
    "artifact_version": "1.0.0",
    "artifact_kind": "performance_evaluation",
    "created_at": "2026-11-30T01:29:00-03:00",
    "dcat_distribution": {
      "media_type": "application/json",
      "storage_format": "JSON",
      "uri_or_table": "urn:predictive-factory:artifacts:evaluate_model_performance_binary"
    }
  },
  "governance_dama": {
    "business_and_semantic_metadata": {
      "domain_name": "predictive_analytics",
      "function_family": "Model Evaluation",
      "iso11179_data_element_concept": "binary_classification_evaluation_metric",
      "semantic_description": "Avaliação de desempenho preditivo em classificação binária, produzida por EvaluateModel(), com as métricas PR_AUC, ROC_AUC, SENSITIVITY, SPECIFICITY e ACCURACY registradas em ML_LIBRARY_METHOD (IDs 2 a 6) e limiar de classificação igual a 0.5."
    },
    "technical_metadata": {
      "serialization_standard": "JSON Schema Draft 2020-12",
      "encoding": "UTF-8",
      "physical_schema_ref": "urn:predictive-factory:schemas:artifact-contract:evaluate-model-performance-binary:v1",
      "storage_engine": "R / Oracle / DuckDB"
    },
    "operational_metadata": {
      "pipeline_orchestrator": "targets",
      "node_name": "evaluate_model_performance_binary",
      "lifecycle_stage_iso5338": "model_verification_and_validation"
    }
  },
  "generating_tool": {
    "tool_name": "yardstick",
    "tool_ecosystem": "R",
    "tool_version": "runtime",
    "generation_role": "model_evaluation",
    "citation_extraction_command": "citation(\"yardstick\")",
    "bibtex_json": [
      {
        "entry_type": "Manual",
        "citation_key": "yardstick",
        "fields": {
          "title": "yardstick: Tidy Characterizations of Model Performance",
          "author": "Max Kuhn and Davis Vaughan and Emil Hvitfeldt",
          "url": "https://CRAN.R-project.org/package=yardstick"
        }
      }
    ]
  },
  "ml_library_method_references": [
    {
      "id_ml_library_method": 2,
      "method_name": "PR_AUC",
      "method_role": "performance_metric"
    },
    {
      "id_ml_library_method": 3,
      "method_name": "ROC_AUC",
      "method_role": "performance_metric"
    },
    {
      "id_ml_library_method": 4,
      "method_name": "SENSITIVITY",
      "method_role": "performance_metric"
    },
    {
      "id_ml_library_method": 5,
      "method_name": "SPECIFICITY",
      "method_role": "performance_metric"
    },
    {
      "id_ml_library_method": 6,
      "method_name": "ACCURACY",
      "method_role": "performance_metric"
    }
  ],
  "artifact_payload_contract": {
    "payload_schema": {
      "$schema": "https://json-schema.org/draft/2020-12/schema",
      "type": "object",
      "required": [
        "threshold",
        "metrics"
      ],
      "additionalProperties": false,
      "properties": {
        "threshold": {
          "type": "number",
          "const": 0.5
        },
        "metrics": {
          "type": "array",
          "minItems": 5,
          "maxItems": 5,
          "items": {
            "type": "object",
            "required": [
              "id_ml_library_method",
              "metric_description",
              "metric_value"
            ],
            "additionalProperties": false,
            "properties": {
              "id_ml_library_method": {
                "type": "integer",
                "enum": [
                  2,
                  3,
                  4,
                  5,
                  6
                ]
              },
              "metric_description": {
                "type": "string",
                "enum": [
                  "PR_AUC",
                  "ROC_AUC",
                  "SENSITIVITY",
                  "SPECIFICITY",
                  "ACCURACY"
                ]
              },
              "metric_value": {
                "type": "number",
                "minimum": 0,
                "maximum": 1
              }
            }
          }
        }
      }
    },
    "payload_location": {
      "mode": "embedded"
    }
  }
}~');

  -- EVALUATE_MODEL_FEATURE_IMPORTANCE_XGBOOST
  Incluir(9, 'EVALUATE_MODEL_FEATURE_IMPORTANCE_XGBOOST', 'EXPLAIN', 'JSON', 'TABLE', 'JSON', q'~{
  "$schema": "urn:predictive-factory:schemas:artifact-contract:compound:v2",
  "$id": "urn:predictive-factory:schemas:artifact-contract:evaluate-model-feature-importance-xgboost:v1",
  "title": "evaluate_model_feature_importance_xgboost_contract",
  "description": "Contrato de artefato para a importância das features do modelo XGBoost (gain, cover e frequency), produzida por EvaluateModelFeatureImportanceXGBoost() via xgb.importance().",
  "charset_and_language": {
    "encoding": "UTF-8",
    "document_language": "pt_BR",
    "terminology_language": "en_US",
    "rule": "O documento é codificado em UTF-8 e redigido em pt_BR, mantendo os termos técnicos preferenciais e verbetes do vocabulário em en_US conforme a organização do conhecimento do projeto."
  },
  "naming_convention": {
    "own_keys_case": "snake_case",
    "rule": "Todas as chaves próprias do contrato utilizam snake_case; chaves exigidas por padrões externos mantêm sua grafia literal."
  },
  "editorial_style": {
    "tone": [
      "formal",
      "impersonal",
      "technical",
      "didactic"
    ],
    "rule": "A redação textual e descritiva do contrato e de sua documentação associada mantém registro formal, impessoal, técnico e didático."
  },
  "normative_and_scientific_alignment": {
    "alignment_purpose": "international_standards_and_scientific_literature_alignment",
    "standards_and_specifications": [
      {
        "code": "ISO/IEC 22989:2022",
        "title": "Information technology — Artificial intelligence — Concepts and terminology",
        "issuer": "ISO/IEC JTC 1/SC 42",
        "domain_role": "terminology_and_concepts",
        "uri": "https://www.iso.org/standard/74296.html"
      }
    ],
    "knowledge_organization_layers": {
      "conceptual_layer": {
        "bfo_entity_category": "continuant_information_artifact",
        "skos_concept_scheme": "urn:predictive-factory:skos:model-interpretability",
        "taxonomy_path": [
          "predictive_model",
          "model_interpretation",
          "feature_importance"
        ]
      },
      "terminological_layer": {
        "preferred_term": "feature_importance",
        "controlled_vocabulary_ref": "urn:predictive-factory:vocab:xgboost",
        "glossary_entry_id": "evaluate_model_feature_importance_xgboost"
      },
      "implementation_layer": {
        "nomenclature_convention": "snake_case_contract_and_uppercase_sql_identifiers",
        "data_dictionary_ref": "urn:predictive-factory:dd:evaluate-model-feature-importance-xgboost",
        "data_catalog_ref": "urn:predictive-factory:dc:ml-library-method"
      }
    },
    "scientific_references": [
      {
        "citation_key": "chen2016",
        "authors": "Chen, T.; Guestrin, C.",
        "year": 2016,
        "title": "XGBoost: A Scalable Tree Boosting System",
        "venue_or_doi": "https://doi.org/10.1145/2939672.2939785"
      }
    ]
  },
  "contract_identity": {
    "contract_id": "019ad420-0000-7000-8000-000000000002",
    "contract_version": "1.0.0",
    "artifact_id": "019ad420-0000-7000-8000-000000000102",
    "artifact_version": "1.0.0",
    "artifact_kind": "performance_evaluation",
    "created_at": "2026-11-30T01:29:00-03:00",
    "dcat_distribution": {
      "media_type": "application/json",
      "storage_format": "JSON",
      "uri_or_table": "urn:predictive-factory:artifacts:evaluate_model_feature_importance_xgboost"
    }
  },
  "governance_dama": {
    "business_and_semantic_metadata": {
      "domain_name": "predictive_analytics",
      "function_family": "Model Evaluation",
      "iso11179_data_element_concept": "xgboost_feature_importance_metrics",
      "semantic_description": "Importância relativa das features em árvores ajustadas no XGBoost, expressa por gain, frequency e cover."
    },
    "technical_metadata": {
      "serialization_standard": "JSON Schema Draft 2020-12",
      "encoding": "UTF-8",
      "physical_schema_ref": "urn:predictive-factory:schemas:artifact-contract:evaluate-model-feature-importance-xgboost:v1",
      "storage_engine": "R / Oracle / DuckDB"
    },
    "operational_metadata": {
      "pipeline_orchestrator": "targets",
      "node_name": "feature_importance",
      "lifecycle_stage_iso5338": "model_verification_and_validation"
    }
  },
  "generating_tool": {
    "tool_name": "xgboost",
    "tool_ecosystem": "R",
    "tool_version": "runtime",
    "generation_role": "model_evaluation",
    "citation_extraction_command": "citation(\"xgboost\")",
    "bibtex_json": [
      {
        "entry_type": "Manual",
        "citation_key": "xgboost",
        "fields": {
          "title": "xgboost: Extreme Gradient Boosting",
          "author": "Tianqi Chen and Tong He and Michael Benesty and Vadim Khotilovich and Yuan Tang and Hyunsu Cho and Kailong Chen and Rory Mitchell and Ignacio Cano and Tianyi Zhou and Mu Li and Junyuan Xie and Min Lin and Yifeng Geng and Yutian Li and Jiaming Yuan and David Cortes",
          "year": "2026",
          "url": "https://CRAN.R-project.org/package=xgboost"
        }
      }
    ]
  },
  "ml_library_method_references": [
    {
      "id_ml_library_method": 1,
      "method_name": "XGBOOST",
      "method_role": "modeling_algorithm"
    }
  ],
  "artifact_payload_contract": {
    "payload_schema": {
      "$schema": "https://json-schema.org/draft/2020-12/schema",
      "type": "array",
      "items": {
        "type": "object",
        "required": [
          "feature",
          "gain",
          "frequency",
          "cover"
        ],
        "additionalProperties": false,
        "properties": {
          "feature": {
            "type": "string",
            "minLength": 1
          },
          "gain": {
            "type": "number"
          },
          "frequency": {
            "type": "number",
            "minimum": 0
          },
          "cover": {
            "type": "number",
            "minimum": 0
          }
        }
      }
    },
    "payload_location": {
      "mode": "embedded"
    }
  }
}~');

  -- SELECT_FEATURES_FILTER
  Incluir(10, 'SELECT_FEATURES_FILTER', 'MODEL', 'JSON', 'TABLE', 'JSON', q'~{
  "$schema": "urn:predictive-factory:schemas:artifact-contract:compound:v2",
  "$id": "urn:predictive-factory:schemas:artifact-contract:select-features-filter:v1",
  "title": "select_features_filter_contract",
  "description": "Contrato de artefato do resultado da feature selection por filtros: listas de features numéricas e categorias mantidas, limiares dos filtros e SQL de projeção com one-hot encoding, gerado por SelectFeatures() e reaplicado na predição por PredictModelData().",
  "charset_and_language": {
    "encoding": "UTF-8",
    "document_language": "pt_BR",
    "terminology_language": "en_US",
    "rule": "O documento é codificado em UTF-8 e redigido em pt_BR, mantendo os termos técnicos preferenciais e verbetes do vocabulário em en_US conforme a organização do conhecimento do projeto."
  },
  "naming_convention": {
    "own_keys_case": "snake_case",
    "rule": "Todas as chaves próprias do contrato utilizam snake_case; chaves exigidas por padrões externos mantêm sua grafia literal."
  },
  "editorial_style": {
    "tone": [
      "formal",
      "impersonal",
      "technical",
      "didactic"
    ],
    "rule": "A redação textual e descritiva do contrato e de sua documentação associada mantém registro formal, impessoal, técnico e didático."
  },
  "normative_and_scientific_alignment": {
    "alignment_purpose": "international_standards_and_scientific_literature_alignment",
    "standards_and_specifications": [
      {
        "code": "ISO/IEC 11179-3:2023",
        "title": "Information technology — Metadata registries (MDR) — Part 3: Metamodel for registry common facilities",
        "issuer": "ISO/IEC JTC 1/SC 32",
        "domain_role": "metadata_registry_and_naming",
        "uri": "https://www.iso.org/standard/78915.html"
      },
      {
        "code": "ISO/IEC 23053:2022",
        "title": "Framework for Artificial Intelligence (AI) Systems Using Machine Learning (ML)",
        "issuer": "ISO/IEC JTC 1/SC 42",
        "domain_role": "ai_and_ml_lifecycle",
        "uri": "https://www.iso.org/standard/74438.html"
      }
    ],
    "knowledge_organization_layers": {
      "conceptual_layer": {
        "bfo_entity_category": "continuant_information_artifact",
        "skos_concept_scheme": "urn:predictive-factory:skos:feature-selection",
        "taxonomy_path": [
          "predictive_model",
          "binary_classification",
          "feature_selection"
        ]
      },
      "terminological_layer": {
        "preferred_term": "filter_feature_selection",
        "controlled_vocabulary_ref": "urn:predictive-factory:vocab:feature-selection",
        "glossary_entry_id": "select_features_filter"
      },
      "implementation_layer": {
        "nomenclature_convention": "snake_case_contract_and_uppercase_sql_identifiers",
        "data_dictionary_ref": "urn:predictive-factory:dd:select-features-filter",
        "data_catalog_ref": "urn:predictive-factory:dc:ml-library-method"
      }
    },
    "scientific_references": [
      {
        "citation_key": "brito2024",
        "authors": "Brito, J. B. G. et al.",
        "year": 2024,
        "title": "A Framework to Improve Churn Prediction Performance in Retail Banking",
        "venue_or_doi": "https://doi.org/10.1186/s40854-023-00558-3"
      },
      {
        "citation_key": "guyon2003",
        "authors": "Guyon, I.; Elisseeff, A.",
        "year": 2003,
        "title": "An Introduction to Variable and Feature Selection",
        "venue_or_doi": "https://www.jmlr.org/papers/v3/guyon03a.html"
      },
      {
        "citation_key": "kuhn2019",
        "authors": "Kuhn, M.; Johnson, K.",
        "year": 2019,
        "title": "Feature Engineering and Selection: A Practical Approach for Predictive Models",
        "venue_or_doi": "https://www.feat.engineering/"
      }
    ]
  },
  "contract_identity": {
    "contract_id": "019ad420-0000-7000-8000-000000000010",
    "contract_version": "1.0.0",
    "artifact_id": "019ad420-0000-7000-8000-000000000110",
    "artifact_version": "1.0.0",
    "artifact_kind": "feature_selection",
    "created_at": "2026-11-30T01:29:00-03:00",
    "dcat_distribution": {
      "media_type": "application/json",
      "storage_format": "JSON",
      "uri_or_table": "urn:predictive-factory:artifacts:select_features_filter"
    }
  },
  "governance_dama": {
    "business_and_semantic_metadata": {
      "domain_name": "predictive_analytics",
      "function_family": "Feature Selection",
      "iso11179_data_element_concept": "selected_feature_list",
      "semantic_description": "Resultado de SelectFeatures() sobre o treino (SPLIT_ROLE = 'TRAIN') de im.DATA_MODEL: features numéricas e categorias mantidas pelos filtros ZERO_VARIANCE_FILTER e NEAR_ZERO_VARIANCE_FILTER (em SQL no DuckDB) e CORRELATION_FILTER (no R), os limiares usados e o SQL de projeção com o one-hot encoding, reaplicado por PredictModelData() na predição."
    },
    "technical_metadata": {
      "serialization_standard": "JSON Schema Draft 2020-12",
      "encoding": "UTF-8",
      "physical_schema_ref": "urn:predictive-factory:schemas:artifact-contract:select-features-filter:v1",
      "storage_engine": "R / Oracle / DuckDB"
    },
    "operational_metadata": {
      "pipeline_orchestrator": "targets",
      "node_name": "select_features_filter",
      "lifecycle_stage_iso5338": "feature_engineering"
    }
  },
  "generating_tool": {
    "tool_name": "sbyops",
    "tool_ecosystem": "R",
    "tool_version": "runtime",
    "generation_role": "feature_generation",
    "citation_extraction_command": "citation(\"sbyops\")",
    "bibtex_json": [
      {
        "entry_type": "Manual",
        "citation_key": "sbyops",
        "fields": {
          "title": "sbyops: operações numéricas de alto desempenho do projeto",
          "author": "João Batista Gonçalves de Brito"
        }
      }
    ]
  },
  "ml_library_method_references": [
    {
      "id_ml_library_method": 8,
      "method_name": "ZERO_VARIANCE_FILTER",
      "method_role": "feature_selection"
    },
    {
      "id_ml_library_method": 9,
      "method_name": "NEAR_ZERO_VARIANCE_FILTER",
      "method_role": "feature_selection"
    },
    {
      "id_ml_library_method": 10,
      "method_name": "CORRELATION_FILTER",
      "method_role": "feature_selection"
    }
  ],
  "artifact_payload_contract": {
    "payload_schema": {
      "$schema": "https://json-schema.org/draft/2020-12/schema",
      "type": "object",
      "required": [
        "numeric_features",
        "categorical_features",
        "filters",
        "projection_sql",
        "feature_count"
      ],
      "additionalProperties": false,
      "properties": {
        "numeric_features": {
          "description": "Features numéricas e lógicas mantidas, na ordem da matriz do modelo.",
          "type": "array",
          "uniqueItems": true,
          "items": {
            "type": "string"
          }
        },
        "categorical_features": {
          "description": "Features categóricas mantidas e suas categorias, fixadas no treino; cada categoria vira uma coluna 0/1 <FEATURE>_<CATEGORIA>.",
          "type": "object",
          "additionalProperties": {
            "type": "array",
            "minItems": 1,
            "uniqueItems": true,
            "items": {
              "type": "string"
            }
          }
        },
        "filters": {
          "type": "array",
          "minItems": 3,
          "items": {
            "type": "object",
            "required": [
              "id_ml_library_method",
              "method_name",
              "threshold",
              "removed"
            ],
            "additionalProperties": false,
            "properties": {
              "id_ml_library_method": {
                "type": "integer",
                "enum": [
                  8,
                  9,
                  10
                ],
                "description": "Identificador do método em ML_LIBRARY_METHOD."
              },
              "method_name": {
                "type": "string",
                "enum": [
                  "ZERO_VARIANCE_FILTER",
                  "NEAR_ZERO_VARIANCE_FILTER",
                  "CORRELATION_FILTER"
                ]
              },
              "threshold": {
                "type": [
                  "number",
                  "null"
                ],
                "description": "Limiar do filtro (frequência da moda ou correlação absoluta); nulo para variância zero."
              },
              "removed": {
                "type": "array",
                "items": {
                  "type": "string"
                },
                "description": "Features ou categorias removidas pelo filtro."
              }
            }
          }
        },
        "projection_sql": {
          "type": "string",
          "minLength": 1,
          "description": "SELECT aplicado a im.DATA_MODEL ou à base de predição, com imputação, colunas mantidas e one-hot (CASE WHEN por categoria)."
        },
        "feature_count": {
          "type": "integer",
          "minimum": 1,
          "description": "Número de colunas da matriz do modelo após o one-hot."
        }
      }
    },
    "payload_location": {
      "mode": "embedded"
    }
  }
}~');

  -- GENERATE_FEATURE_LINEAGE
  Incluir(11, 'GENERATE_FEATURE_LINEAGE', 'FEATURE', 'JSON', 'DOCUMENT', 'JSON', q'~{
  "$schema": "urn:predictive-factory:schemas:artifact-contract:compound:v2",
  "$id": "urn:predictive-factory:schemas:artifact-contract:generate-feature-lineage:v2",
  "title": "generate_feature_lineage_contract",
  "description": "Contrato de artefato da lineage de features gerada pelas funções GenerateFeatureLineage_*: lista ordenada de etapas (steps), uma por CTAS executado por DbCreateTableMemoryFromQuery(), com o resumo SHA-256 da query renderizada (texto em ML_FEATURE_LINEAGE.LINEAGE_QUERY), os parâmetros do template PL/SQL, o diagnóstico de execução no Oracle Database (plano, estatísticas do cursor, operações, ambiente do otimizador) e a descrição da tabela criada (atributos, colunas, segmentos e população In-Memory), persistida em ML_FEATURE_LINEAGE.LINEAGE_CONTENT (BLOB JSON).",
  "charset_and_language": {
    "encoding": "UTF-8",
    "document_language": "pt_BR",
    "terminology_language": "en_US",
    "rule": "O documento é codificado em UTF-8 e redigido em pt_BR, mantendo os termos técnicos preferenciais e verbetes do vocabulário em en_US conforme a organização do conhecimento do projeto."
  },
  "naming_convention": {
    "own_keys_case": "snake_case",
    "rule": "Todas as chaves próprias do contrato utilizam snake_case; chaves exigidas por padrões externos mantêm sua grafia literal."
  },
  "editorial_style": {
    "tone": [
      "formal",
      "impersonal",
      "technical",
      "didactic"
    ],
    "rule": "A redação textual e descritiva do contrato e de sua documentação associada mantém registro formal, impessoal, técnico e didático."
  },
  "normative_and_scientific_alignment": {
    "alignment_purpose": "international_standards_and_scientific_literature_alignment",
    "standards_and_specifications": [
      {
        "code": "OpenLineage 2-0-2",
        "title": "OpenLineage Specification",
        "issuer": "LF AI & Data Foundation",
        "domain_role": "runtime_and_column_lineage",
        "uri": "https://openlineage.io/spec/2-0-2/OpenLineage.json"
      },
      {
        "code": "ISO/IEC 5259-1:2024",
        "title": "Artificial intelligence — Data quality for analytics and machine learning (ML) — Part 1: Overview, terminology, and examples",
        "issuer": "ISO/IEC JTC 1/SC 42",
        "domain_role": "data_quality_for_ml",
        "uri": "https://www.iso.org/standard/81088.html"
      }
    ],
    "knowledge_organization_layers": {
      "conceptual_layer": {
        "bfo_entity_category": "continuant_information_artifact",
        "skos_concept_scheme": "urn:predictive-factory:skos:feature-lineage",
        "taxonomy_path": [
          "feature_store",
          "feature_lineage",
          "execution_diagnostic"
        ]
      },
      "terminological_layer": {
        "preferred_term": "feature_lineage",
        "controlled_vocabulary_ref": "urn:predictive-factory:vocab:feature-lineage",
        "glossary_entry_id": "lineage"
      },
      "implementation_layer": {
        "nomenclature_convention": "snake_case_contract_and_uppercase_sql_identifiers",
        "data_dictionary_ref": "urn:predictive-factory:dd:generate-feature-lineage",
        "data_catalog_ref": "urn:predictive-factory:dc:feature-store"
      }
    },
    "scientific_references": [
      {
        "citation_key": "brito2024",
        "authors": "Brito, J. B. G. et al.",
        "year": 2024,
        "title": "A framework to improve churn prediction performance in retail banking",
        "venue_or_doi": "https://doi.org/10.1186/s40854-023-00558-3"
      }
    ]
  },
  "contract_identity": {
    "contract_id": "019ad420-0000-7000-8000-000000000011",
    "contract_version": "1.0.0",
    "artifact_id": "019ad420-0000-7000-8000-000000000111",
    "artifact_version": "1.0.0",
    "artifact_kind": "feature_lineage",
    "created_at": "2026-12-01T07:30:00-03:00",
    "dcat_distribution": {
      "media_type": "application/json",
      "storage_format": "JSON_BLOB",
      "uri_or_table": "ML_FEATURE_LINEAGE.LINEAGE_CONTENT"
    }
  },
  "governance_dama": {
    "business_and_semantic_metadata": {
      "domain_name": "predictive_analytics",
      "function_family": "Feature Engineering",
      "iso11179_data_element_concept": "feature_lineage_execution_record",
      "semantic_description": "Registro da lineage de uma tabela de features do Oracle Database: as etapas de CTAS que a produziram, cada uma com a query geradora, os parâmetros do template e o diagnóstico de execução, obtidos sem Diagnostics Pack ou Tuning Pack."
    },
    "technical_metadata": {
      "serialization_standard": "JSON Schema Draft 2020-12",
      "encoding": "UTF-8",
      "physical_schema_ref": "ML_FEATURE_LINEAGE.LINEAGE_CONTENT",
      "storage_engine": "Oracle Database 19c EE (BLOB) / DuckDB"
    },
    "operational_metadata": {
      "pipeline_orchestrator": "targets",
      "node_name": "generate_feature_lineage",
      "lifecycle_stage_iso5338": "feature_engineering"
    }
  },
  "generating_tool": {
    "tool_name": "Oracle Database",
    "tool_ecosystem": "SQL",
    "tool_version": "runtime",
    "generation_role": "feature_generation"
  },
  "artifact_payload_contract": {
    "payload_schema": {
      "$schema": "https://json-schema.org/draft/2020-12/schema",
      "type": "object",
      "required": [
        "steps"
      ],
      "additionalProperties": false,
      "properties": {
        "steps": {
          "description": "Etapas de CTAS da lineage, na ordem de execução; a última cria a tabela final da lineage.",
          "type": "array",
          "minItems": 1,
          "items": {
            "$ref": "#/$defs/ctas_step"
          }
        }
      },
      "$defs": {
        "node_script": {
          "type": "object",
          "required": [
            "sql_script",
            "sql_sha256"
          ],
          "additionalProperties": false,
          "properties": {
            "sql_script": {
              "description": "Texto SQL executado.",
              "type": "string",
              "minLength": 1
            },
            "sql_sha256": {
              "description": "Resumo SHA-256 de sql_script.",
              "type": "string",
              "pattern": "^[a-f0-9]{64}$"
            }
          }
        },
        "ctas_step": {
          "type": "object",
          "required": [
            "tag_id",
            "collected_at",
            "sql_id",
            "child_number",
            "query",
            "node_scripts",
            "execution_plan",
            "cursor_statistics",
            "plan_operations",
            "optimizer_environment",
            "table_attributes",
            "table_columns",
            "table_segments",
            "inmemory_segments"
          ],
          "additionalProperties": false,
          "properties": {
            "tag_id": {
              "description": "Tag fixa da lineage no comentário PF_LINEAGE do INSERT da carga: pasta base do projeto e nome da tabela, em identificador Oracle.",
              "type": "string",
              "pattern": "^[A-Z][A-Z0-9_]{0,127}$"
            },
            "collected_at": {
              "description": "Instante da coleta do diagnóstico, registrado pelo orquestrador ao final das consultas.",
              "type": "string",
              "format": "date-time"
            },
            "sql_id": {
              "description": "SQL_ID do cursor do CTAS em V$SQL, copiado de cursor_statistics.",
              "type": "string",
              "pattern": "^[0-9a-z]{13}$"
            },
            "child_number": {
              "description": "Número do cursor filho do CTAS em V$SQL, copiado de cursor_statistics.",
              "type": "integer",
              "minimum": 0
            },
            "query": {
              "description": "Resumo SHA-256 da query geradora das features, cujo texto fica em ML_FEATURE_LINEAGE.LINEAGE_QUERY, e parâmetros usados na renderização do template PL/SQL.",
              "type": "object",
              "required": [
                "query_sha256",
                "template_parameters"
              ],
              "additionalProperties": false,
              "properties": {
                "query_sha256": {
                  "description": "Resumo SHA-256 do SQL renderizado no R (conteúdo de {{tag_query_content}}), gravado em LINEAGE_QUERY e idêntico entre meses porque as datas entram como bind variables.",
                  "type": "string",
                  "pattern": "^[a-f0-9]{64}$"
                },
                "template_parameters": {
                  "description": "Parâmetros do template PL/SQL: table_name, parallel_degree, partition_clause e bind_variables (declarações das variáveis do bloco).",
                  "type": "object",
                  "required": [
                    "table_name"
                  ],
                  "additionalProperties": {
                    "type": "string"
                  },
                  "properties": {
                    "table_name": {
                      "type": "string",
                      "minLength": 1
                    }
                  }
                }
              }
            },
            "node_scripts": {
              "description": "Script SQL executado para gerar cada nó do diagnóstico, após a substituição dos placeholders, com o respectivo resumo SHA-256.",
              "type": "object",
              "required": [
                "execution_plan",
                "cursor_statistics",
                "plan_operations",
                "optimizer_environment",
                "table_attributes",
                "table_columns",
                "table_segments",
                "inmemory_segments"
              ],
              "additionalProperties": false,
              "properties": {
                "execution_plan": {
                  "$ref": "#/$defs/node_script"
                },
                "cursor_statistics": {
                  "$ref": "#/$defs/node_script"
                },
                "plan_operations": {
                  "$ref": "#/$defs/node_script"
                },
                "optimizer_environment": {
                  "$ref": "#/$defs/node_script"
                },
                "table_attributes": {
                  "$ref": "#/$defs/node_script"
                },
                "table_columns": {
                  "$ref": "#/$defs/node_script"
                },
                "table_segments": {
                  "$ref": "#/$defs/node_script"
                },
                "inmemory_segments": {
                  "$ref": "#/$defs/node_script"
                }
              }
            },
            "execution_plan": {
              "description": "Saída de DBMS_XPLAN.DISPLAY_CURSOR no formato ADVANCED ALLSTATS +ADAPTIVE +HINT_REPORT, uma linha por item.",
              "type": "array",
              "minItems": 1,
              "items": {
                "type": "string"
              }
            },
            "cursor_statistics": {
              "description": "Linha do cursor mais recente com a tag em V$SQL; chaves com os nomes das colunas da view.",
              "type": "object",
              "required": [
                "SQL_ID",
                "ELAPSED_TIME",
                "CPU_TIME",
                "ROWS_PROCESSED"
              ],
              "additionalProperties": true
            },
            "plan_operations": {
              "description": "Linhas de V$SQL_PLAN_STATISTICS_ALL do cursor, ordenadas por ID.",
              "type": "array",
              "minItems": 1,
              "items": {
                "type": "object",
                "required": [
                  "ID",
                  "OPERATION"
                ],
                "additionalProperties": true
              }
            },
            "optimizer_environment": {
              "description": "Parâmetros do otimizador em V$SQL_OPTIMIZER_ENV no momento do parse.",
              "type": "array",
              "items": {
                "type": "object",
                "required": [
                  "NAME",
                  "VALUE",
                  "ISDEFAULT"
                ],
                "additionalProperties": false,
                "properties": {
                  "NAME": {
                    "type": "string"
                  },
                  "VALUE": {
                    "type": [
                      "string",
                      "null"
                    ]
                  },
                  "ISDEFAULT": {
                    "type": "string"
                  }
                }
              }
            },
            "table_attributes": {
              "description": "Linha da tabela criada em USER_TABLES, acrescida de OWNER, CREATED e LAST_DDL_TIME.",
              "type": "object",
              "required": [
                "OWNER",
                "TABLE_NAME"
              ],
              "additionalProperties": true
            },
            "table_columns": {
              "description": "Colunas da tabela criada em USER_TAB_COLUMNS, ordenadas por COLUMN_ID.",
              "type": "array",
              "minItems": 1,
              "items": {
                "type": "object",
                "required": [
                  "COLUMN_ID",
                  "COLUMN_NAME",
                  "DATA_TYPE"
                ],
                "additionalProperties": false,
                "properties": {
                  "COLUMN_ID": {
                    "type": "integer",
                    "minimum": 1
                  },
                  "COLUMN_NAME": {
                    "type": "string"
                  },
                  "DATA_TYPE": {
                    "type": "string"
                  },
                  "DATA_LENGTH": {
                    "type": [
                      "integer",
                      "null"
                    ]
                  },
                  "CHAR_LENGTH": {
                    "type": [
                      "integer",
                      "null"
                    ]
                  },
                  "DATA_PRECISION": {
                    "type": [
                      "integer",
                      "null"
                    ]
                  },
                  "DATA_SCALE": {
                    "type": [
                      "integer",
                      "null"
                    ]
                  },
                  "NULLABLE": {
                    "type": "string",
                    "enum": [
                      "Y",
                      "N"
                    ]
                  }
                }
              }
            },
            "table_segments": {
              "description": "Segmentos da tabela criada em USER_SEGMENTS (um por partição ou subpartição).",
              "type": "array",
              "minItems": 1,
              "items": {
                "type": "object",
                "required": [
                  "SEGMENT_NAME",
                  "BYTES"
                ],
                "additionalProperties": true
              }
            },
            "inmemory_segments": {
              "description": "Segmentos em V$IM_SEGMENTS; nulo quando a população In-Memory ainda não iniciou.",
              "type": [
                "array",
                "null"
              ],
              "items": {
                "type": "object",
                "required": [
                  "SEGMENT_NAME",
                  "POPULATE_STATUS"
                ],
                "additionalProperties": true
              }
            }
          }
        }
      }
    },
    "payload_location": {
      "mode": "database_blob",
      "uri_or_column": "ML_FEATURE_LINEAGE.LINEAGE_CONTENT"
    }
  }
}~');

  -- VETIVER_MODEL_CARD
  Incluir(12, 'VETIVER_MODEL_CARD', 'AUDIT', 'PDF', 'REPORT', 'RAW', q'~{
  "$schema": "urn:predictive-factory:schemas:artifact-contract:compound:v2",
  "$id": "urn:predictive-factory:schemas:artifact-contract:vetiver-model-card:v1",
  "title": "vetiver_model_card_contract",
  "description": "Contrato de artefato para o model card do modelo em PDF, gerado por PublishVetiverModelCard() a partir do objeto vetiver, das métricas do holdout, da importância das features e do texto da learning task, nas seções de Mitchell et al. (2019).",
  "charset_and_language": {
    "encoding": "UTF-8",
    "document_language": "pt_BR",
    "terminology_language": "en_US",
    "rule": "O documento é codificado em UTF-8 e redigido em pt_BR, mantendo os termos técnicos preferenciais e verbetes do vocabulário em en_US conforme a organização do conhecimento do projeto."
  },
  "naming_convention": {
    "own_keys_case": "snake_case",
    "rule": "Todas as chaves próprias do contrato utilizam snake_case; chaves exigidas por padrões externos mantêm sua grafia literal."
  },
  "editorial_style": {
    "tone": [
      "formal",
      "impersonal",
      "technical",
      "didactic"
    ],
    "rule": "A redação textual e descritiva do contrato e de sua documentação associada mantém registro formal, impessoal, técnico e didático."
  },
  "normative_and_scientific_alignment": {
    "alignment_purpose": "international_standards_and_scientific_literature_alignment",
    "standards_and_specifications": [
      {
        "code": "ISO/IEC 23053:2022",
        "title": "Framework for Artificial Intelligence (AI) Systems Using Machine Learning (ML)",
        "issuer": "ISO/IEC JTC 1/SC 42",
        "domain_role": "ai_and_ml_lifecycle",
        "uri": "https://www.iso.org/standard/74438.html"
      },
      {
        "code": "ISO/IEC 5338:2023",
        "title": "Information technology — Artificial intelligence — AI system life cycle processes",
        "issuer": "ISO/IEC JTC 1/SC 42",
        "domain_role": "ai_and_ml_lifecycle",
        "uri": "https://www.iso.org/standard/81118.html"
      }
    ],
    "knowledge_organization_layers": {
      "conceptual_layer": {
        "bfo_entity_category": "continuant_information_artifact",
        "skos_concept_scheme": "urn:predictive-factory:skos:model-documentation",
        "taxonomy_path": [
          "predictive_model",
          "model_documentation",
          "model_card"
        ]
      },
      "terminological_layer": {
        "preferred_term": "model_card",
        "controlled_vocabulary_ref": "urn:predictive-factory:vocab:model-documentation",
        "glossary_entry_id": "vetiver_model_card"
      },
      "implementation_layer": {
        "nomenclature_convention": "snake_case_contract_and_uppercase_sql_identifiers",
        "data_dictionary_ref": "urn:predictive-factory:dd:vetiver-model-card",
        "data_catalog_ref": "urn:predictive-factory:dc:model-documentation"
      }
    },
    "scientific_references": [
      {
        "citation_key": "mitchell2019",
        "authors": "Mitchell, M.; Wu, S.; Zaldivar, A.; Barnes, P.; Vasserman, L.; Hutchinson, B.; Spitzer, E.; Raji, I. D.; Gebru, T.",
        "year": 2019,
        "title": "Model Cards for Model Reporting",
        "venue_or_doi": "https://doi.org/10.1145/3287560.3287596"
      },
      {
        "citation_key": "brito2024",
        "authors": "Brito, J. B. G. et al.",
        "year": 2024,
        "title": "A framework to improve churn prediction performance in retail banking",
        "venue_or_doi": "https://doi.org/10.1186/s40854-023-00558-3"
      }
    ]
  },
  "contract_identity": {
    "contract_id": "019ad420-0000-7000-8000-000000000012",
    "contract_version": "1.0.0",
    "artifact_id": "019ad420-0000-7000-8000-000000000112",
    "artifact_version": "1.0.0",
    "artifact_kind": "performance_evaluation",
    "created_at": "2026-12-02T23:45:00-03:00",
    "dcat_distribution": {
      "media_type": "application/pdf",
      "storage_format": "PDF",
      "uri_or_table": "ML_MODEL_ARTIFACT.CONTENT_RAW"
    }
  },
  "governance_dama": {
    "business_and_semantic_metadata": {
      "domain_name": "predictive_analytics",
      "function_family": "Model Documentation",
      "iso11179_data_element_concept": "model_card_document",
      "semantic_description": "Documento de transparência do modelo com detalhes, uso pretendido, fatores, métricas, dados, análises quantitativas, considerações éticas e ressalvas."
    },
    "technical_metadata": {
      "serialization_standard": "PDF (ISO 32000)",
      "encoding": "UTF-8",
      "physical_schema_ref": "ML_MODEL_ARTIFACT.CONTENT_RAW",
      "storage_engine": "Oracle Database 19c EE (BLOB) / DuckDB"
    },
    "operational_metadata": {
      "pipeline_orchestrator": "targets",
      "node_name": "vetiver_model_card",
      "lifecycle_stage_iso5338": "model_verification_and_validation"
    }
  },
  "generating_tool": {
    "tool_name": "vetiver",
    "tool_ecosystem": "R",
    "tool_version": "runtime",
    "generation_role": "model_evaluation",
    "citation_extraction_command": "citation(\"vetiver\")",
    "bibtex_json": [
      {
        "entry_type": "Manual",
        "citation_key": "vetiver",
        "fields": {
          "title": "vetiver: Version, Share, Deploy, and Monitor Models",
          "author": "Julia Silge",
          "year": "2026",
          "url": "https://CRAN.R-project.org/package=vetiver"
        }
      }
    ]
  },
  "ml_library_method_references": [
    {
      "id_ml_library_method": 1,
      "method_name": "XGBOOST",
      "method_role": "modeling_algorithm"
    },
    {
      "id_ml_library_method": 2,
      "method_name": "PR_AUC",
      "method_role": "performance_metric"
    },
    {
      "id_ml_library_method": 3,
      "method_name": "ROC_AUC",
      "method_role": "performance_metric"
    }
  ],
  "artifact_payload_contract": {
    "payload_schema": {
      "$schema": "https://json-schema.org/draft/2020-12/schema",
      "type": "string",
      "contentMediaType": "application/pdf",
      "description": "Bytes do model card em PDF, gravados sem compressão adicional."
    },
    "payload_location": {
      "mode": "database_blob",
      "uri_or_column": "ML_MODEL_ARTIFACT.CONTENT_RAW"
    }
  }
}~');

  -- POINTBLANK_VALID_I
  Incluir(13, 'POINTBLANK_VALID_I', 'AUDIT', 'HTML', 'REPORT', 'TEXT', q'~{
  "$schema": "urn:predictive-factory:schemas:artifact-contract:compound:v2",
  "$id": "urn:predictive-factory:schemas:artifact-contract:pointblank-valid-i:v1",
  "title": "pointblank_valid_i_contract",
  "description": "Contrato de artefato para o relatório de conformidade da feature store com o DDL de ML_FEATURE_STORE (tipos, colunas obrigatórias e restrições CHECK), gerado em HTML por PublishPointblankAgent() no fluxo VALID-I do pointblank, para as gerações de treino e de predição do modelo.",
  "charset_and_language": {
    "encoding": "UTF-8",
    "document_language": "pt_BR",
    "terminology_language": "en_US",
    "rule": "O documento é codificado em UTF-8 e redigido em pt_BR, mantendo os termos técnicos preferenciais e verbetes do vocabulário em en_US conforme a organização do conhecimento do projeto."
  },
  "naming_convention": {
    "own_keys_case": "snake_case",
    "rule": "Todas as chaves próprias do contrato utilizam snake_case; chaves exigidas por padrões externos mantêm sua grafia literal."
  },
  "editorial_style": {
    "tone": [
      "formal",
      "impersonal",
      "technical",
      "didactic"
    ],
    "rule": "A redação textual e descritiva do contrato e de sua documentação associada mantém registro formal, impessoal, técnico e didático."
  },
  "normative_and_scientific_alignment": {
    "alignment_purpose": "international_standards_and_scientific_literature_alignment",
    "standards_and_specifications": [
      {
        "code": "ISO/IEC 5338:2023",
        "title": "Information technology — Artificial intelligence — AI system life cycle processes",
        "issuer": "ISO/IEC JTC 1/SC 42",
        "domain_role": "ai_and_ml_lifecycle",
        "uri": "https://www.iso.org/standard/81118.html"
      },
      {
        "code": "ISO/IEC 11179-3:2023",
        "title": "Information technology — Metadata registries (MDR) — Part 3: Metamodel for registry common facilities",
        "issuer": "ISO/IEC JTC 1/SC 32",
        "domain_role": "metadata_registry_and_naming",
        "uri": "https://www.iso.org/standard/78915.html"
      }
    ],
    "knowledge_organization_layers": {
      "conceptual_layer": {
        "bfo_entity_category": "continuant_information_artifact",
        "skos_concept_scheme": "urn:predictive-factory:skos:data-quality",
        "taxonomy_path": [
          "feature_store",
          "data_quality",
          "conformance_report"
        ]
      },
      "terminological_layer": {
        "preferred_term": "data_quality_report",
        "controlled_vocabulary_ref": "urn:predictive-factory:vocab:data-quality",
        "glossary_entry_id": "pointblank_valid_i"
      },
      "implementation_layer": {
        "nomenclature_convention": "snake_case_contract_and_uppercase_sql_identifiers",
        "data_dictionary_ref": "urn:predictive-factory:dd:pointblank-valid-i",
        "data_catalog_ref": "urn:predictive-factory:dc:feature-store"
      }
    },
    "scientific_references": [
      {
        "citation_key": "brito2024",
        "authors": "Brito, J. B. G. et al.",
        "year": 2024,
        "title": "A framework to improve churn prediction performance in retail banking",
        "venue_or_doi": "https://doi.org/10.1186/s40854-023-00558-3"
      }
    ]
  },
  "contract_identity": {
    "contract_id": "019ad420-0000-7000-8000-000000000013",
    "contract_version": "1.0.0",
    "artifact_id": "019ad420-0000-7000-8000-000000000113",
    "artifact_version": "1.0.0",
    "artifact_kind": "feature_store",
    "created_at": "2026-12-02T23:45:00-03:00",
    "dcat_distribution": {
      "media_type": "text/html",
      "storage_format": "HTML",
      "uri_or_table": "ML_MODEL_ARTIFACT.CONTENT_TEXT"
    }
  },
  "governance_dama": {
    "business_and_semantic_metadata": {
      "domain_name": "predictive_analytics",
      "function_family": "Data Quality Reporting",
      "iso11179_data_element_concept": "feature_store_conformance_report",
      "semantic_description": "Relatório do agent do pointblank com uma regra por restrição do DDL, por lineage e por geração de features, e o resultado no DuckDB."
    },
    "technical_metadata": {
      "serialization_standard": "HTML (WHATWG HTML Living Standard)",
      "encoding": "UTF-8",
      "physical_schema_ref": "ML_MODEL_ARTIFACT.CONTENT_TEXT",
      "storage_engine": "Oracle Database 19c EE (BLOB) / DuckDB"
    },
    "operational_metadata": {
      "pipeline_orchestrator": "targets",
      "node_name": "pointblank_agent",
      "lifecycle_stage_iso5338": "data_acquisition_and_preparation"
    }
  },
  "generating_tool": {
    "tool_name": "pointblank",
    "tool_ecosystem": "R",
    "tool_version": "runtime",
    "generation_role": "other",
    "citation_extraction_command": "citation(\"pointblank\")",
    "bibtex_json": [
      {
        "entry_type": "Manual",
        "citation_key": "pointblank",
        "fields": {
          "title": "pointblank: Data Validation and Organization of Metadata for Local and Remote Tables",
          "author": "Richard Iannone",
          "year": "2026",
          "url": "https://CRAN.R-project.org/package=pointblank"
        }
      }
    ]
  },
  "ml_library_method_references": [
    {
      "id_ml_library_method": 1,
      "method_name": "XGBOOST",
      "method_role": "modeling_algorithm"
    }
  ],
  "artifact_payload_contract": {
    "payload_schema": {
      "$schema": "https://json-schema.org/draft/2020-12/schema",
      "type": "string",
      "contentMediaType": "text/html",
      "minLength": 1,
      "description": "Relatório HTML do agent do pointblank (export_report)."
    },
    "payload_location": {
      "mode": "database_blob",
      "uri_or_column": "ML_MODEL_ARTIFACT.CONTENT_TEXT"
    }
  }
}~');

  -- POINTBLANK_INFO
  Incluir(14, 'POINTBLANK_INFO', 'FEATURE', 'HTML', 'DOCUMENT', 'TEXT', q'~{
  "$schema": "urn:predictive-factory:schemas:artifact-contract:compound:v2",
  "$id": "urn:predictive-factory:schemas:artifact-contract:pointblank-info:v1",
  "title": "pointblank_info_contract",
  "description": "Contrato de artefato para o dicionário da feature store, com descrição, lineage, tipo, obrigatoriedade e regra de cada coluna de ML_FEATURE_STORE e as normas de referência, gerado em HTML por PublishPointblankInformant() com o informant do pointblank.",
  "charset_and_language": {
    "encoding": "UTF-8",
    "document_language": "pt_BR",
    "terminology_language": "en_US",
    "rule": "O documento é codificado em UTF-8 e redigido em pt_BR, mantendo os termos técnicos preferenciais e verbetes do vocabulário em en_US conforme a organização do conhecimento do projeto."
  },
  "naming_convention": {
    "own_keys_case": "snake_case",
    "rule": "Todas as chaves próprias do contrato utilizam snake_case; chaves exigidas por padrões externos mantêm sua grafia literal."
  },
  "editorial_style": {
    "tone": [
      "formal",
      "impersonal",
      "technical",
      "didactic"
    ],
    "rule": "A redação textual e descritiva do contrato e de sua documentação associada mantém registro formal, impessoal, técnico e didático."
  },
  "normative_and_scientific_alignment": {
    "alignment_purpose": "international_standards_and_scientific_literature_alignment",
    "standards_and_specifications": [
      {
        "code": "ISO/IEC 11179-3:2023",
        "title": "Information technology — Metadata registries (MDR) — Part 3: Metamodel for registry common facilities",
        "issuer": "ISO/IEC JTC 1/SC 32",
        "domain_role": "metadata_registry_and_naming",
        "uri": "https://www.iso.org/standard/78915.html"
      },
      {
        "code": "ISO/IEC 5338:2023",
        "title": "Information technology — Artificial intelligence — AI system life cycle processes",
        "issuer": "ISO/IEC JTC 1/SC 42",
        "domain_role": "ai_and_ml_lifecycle",
        "uri": "https://www.iso.org/standard/81118.html"
      }
    ],
    "knowledge_organization_layers": {
      "conceptual_layer": {
        "bfo_entity_category": "continuant_information_artifact",
        "skos_concept_scheme": "urn:predictive-factory:skos:data-dictionary",
        "taxonomy_path": [
          "feature_store",
          "metadata",
          "data_dictionary"
        ]
      },
      "terminological_layer": {
        "preferred_term": "data_dictionary",
        "controlled_vocabulary_ref": "urn:predictive-factory:vocab:data-dictionary",
        "glossary_entry_id": "pointblank_info"
      },
      "implementation_layer": {
        "nomenclature_convention": "snake_case_contract_and_uppercase_sql_identifiers",
        "data_dictionary_ref": "urn:predictive-factory:dd:pointblank-info",
        "data_catalog_ref": "urn:predictive-factory:dc:feature-store"
      }
    },
    "scientific_references": [
      {
        "citation_key": "brito2024",
        "authors": "Brito, J. B. G. et al.",
        "year": 2024,
        "title": "A framework to improve churn prediction performance in retail banking",
        "venue_or_doi": "https://doi.org/10.1186/s40854-023-00558-3"
      }
    ]
  },
  "contract_identity": {
    "contract_id": "019ad420-0000-7000-8000-000000000014",
    "contract_version": "1.0.0",
    "artifact_id": "019ad420-0000-7000-8000-000000000114",
    "artifact_version": "1.0.0",
    "artifact_kind": "feature_store",
    "created_at": "2026-12-02T23:45:00-03:00",
    "dcat_distribution": {
      "media_type": "text/html",
      "storage_format": "HTML",
      "uri_or_table": "ML_MODEL_ARTIFACT.CONTENT_TEXT"
    }
  },
  "governance_dama": {
    "business_and_semantic_metadata": {
      "domain_name": "predictive_analytics",
      "function_family": "Information Management",
      "iso11179_data_element_concept": "feature_store_data_dictionary",
      "semantic_description": "Dicionário de dados da feature store produzido pelo informant do pointblank, sem valores de clientes."
    },
    "technical_metadata": {
      "serialization_standard": "HTML (WHATWG HTML Living Standard)",
      "encoding": "UTF-8",
      "physical_schema_ref": "ML_MODEL_ARTIFACT.CONTENT_TEXT",
      "storage_engine": "Oracle Database 19c EE (BLOB) / DuckDB"
    },
    "operational_metadata": {
      "pipeline_orchestrator": "targets",
      "node_name": "pointblank_informant",
      "lifecycle_stage_iso5338": "feature_engineering"
    }
  },
  "generating_tool": {
    "tool_name": "pointblank",
    "tool_ecosystem": "R",
    "tool_version": "runtime",
    "generation_role": "meta_record_generation",
    "citation_extraction_command": "citation(\"pointblank\")",
    "bibtex_json": [
      {
        "entry_type": "Manual",
        "citation_key": "pointblank",
        "fields": {
          "title": "pointblank: Data Validation and Organization of Metadata for Local and Remote Tables",
          "author": "Richard Iannone",
          "year": "2026",
          "url": "https://CRAN.R-project.org/package=pointblank"
        }
      }
    ]
  },
  "ml_library_method_references": [
    {
      "id_ml_library_method": 1,
      "method_name": "XGBOOST",
      "method_role": "modeling_algorithm"
    }
  ],
  "artifact_payload_contract": {
    "payload_schema": {
      "$schema": "https://json-schema.org/draft/2020-12/schema",
      "type": "string",
      "contentMediaType": "text/html",
      "minLength": 1,
      "description": "Relatório HTML do informant do pointblank (export_report)."
    },
    "payload_location": {
      "mode": "database_blob",
      "uri_or_column": "ML_MODEL_ARTIFACT.CONTENT_TEXT"
    }
  }
}~');

  -- Efetivacao da carga
  COMMIT;
END;
/


-- ======================================================================================
-- ML_FEATURE_GENERATION
-- ======================================================================================
/*
#' @title Criação da tabela ML_FEATURE_GENERATION
#'
#' @description
#' Cria o registro das gerações de features. Cada geração é identificada pela data de
#' referência, pela janela histórica (`LANDMARK_WINDOW`) e pela janela de sumarização
#' (`SUMMARY_WINDOW`) e reúne várias linhagens de features.
#'
#' @details
#' Um modelo que requer as mesmas data e janelas reutiliza a geração existente. As
#' features de treino de um modelo vêm da geração com data igual a `DATA_REFERENCIA` do
#' modelo menos `PREDICTION_HORIZON` meses; a predição usa a geração da própria data de
#' referência.
#'
#' Etapas:
#'
#' 1. Cria a tabela; o identificador é atribuído pela sequence do DuckDB nativo (`dk`) na
#'     consolidação da execução e copiado no deploy.
#' 1. Cria os índices da chave primária e da chave natural.
#' 1. Cria as restrições de chave, de data no primeiro dia do mês, de faixa da janela
#'     histórica, de relação entre as janelas e de JSON em `LINEAGE_CONTRACT`.
#'
#' Dependências: nenhuma.
#'
#' Convenções do projeto:
#'
#' - Dados em `BDQ_001_DUUD` e índices em `BDQ_001_IUUB`; `LOGGING` em tabelas e LOBs.
#' - Chave estrangeira para tabela que não é `ML_*`: `RELY DISABLE NOVALIDATE`.
#' - Anotações `TABLE_ORIGIN`, `TABLE_ROLE` e `TABLE_LIFECYCLE` (Oracle 19.28 ou
#'     superior).
#'
#' @references
#' 1. ORACLE. *Oracle Database SQL Language Reference 19c*: CREATE TABLE.
#'     https://docs.oracle.com/en/database/oracle/oracle-database/19/sqlrf/CREATE-TABLE.html
#' 1. ORACLE. *Oracle Database New Features 19c*: Release Update 19.28.
#'     https://docs.oracle.com/en/database/oracle/oracle-database/19/newft/ru-19-28.html
#' 1. ORACLE. *Oracle Database JSON Developer's Guide 19c*.
#'     https://docs.oracle.com/en/database/oracle/oracle-database/19/adjsn/
#'
#' @md
#'
#' @author
#' {{< include /docs/authors.qmd >}}
*/

-- Criacao da tabela de geracoes de features
CREATE TABLE ML_FEATURE_GENERATION (
  ID_ML_FEATURE_GENERATION NUMBER(8) NOT NULL,
  DATA_REFERENCIA          DATE          NOT NULL,
  LANDMARK_WINDOW          NUMBER(3)     NOT NULL,
  SUMMARY_WINDOW           NUMBER(3)     NOT NULL,
  LINEAGE_CONTRACT         BLOB
)
SEGMENT CREATION DEFERRED
ORGANIZATION HEAP
TABLESPACE BDQ_001_DUUD
PCTFREE 0
INITRANS 1
STORAGE (
  BUFFER_POOL DEFAULT
  FLASH_CACHE DEFAULT
  CELL_FLASH_CACHE DEFAULT
)
LOGGING
ROW STORE COMPRESS ADVANCED
NO INMEMORY
ANNOTATIONS (
  TABLE_ORIGIN    'PREDICTIVE_FACTORY',
  TABLE_ROLE      'ANALYTICS',
  TABLE_LIFECYCLE 'ACTIVE'
)
LOB (LINEAGE_CONTRACT) STORE AS SECUREFILE LOB_ML_FEATURE_GENERATION_LINEAGE_CONTRACT (
  TABLESPACE BDQ_001_DUUD
  DISABLE STORAGE IN ROW
  RETENTION AUTO
  DEDUPLICATE
  COMPRESS HIGH
  DECRYPT
  NOCACHE
  LOGGING
)
READ WRITE
INDEXING ON
NOCACHE
RESULT_CACHE (MODE DEFAULT)
NOPARALLEL
NOROWDEPENDENCIES
DISABLE ROW MOVEMENT;

-- Indice da chave primaria
CREATE UNIQUE INDEX PK_ML_FEATURE_GENERATION ON ML_FEATURE_GENERATION (ID_ML_FEATURE_GENERATION)
TABLESPACE BDQ_001_IUUB PCTFREE 0 INITRANS 2 LOGGING NOPARALLEL NOCOMPRESS;

-- Indice da chave natural
CREATE UNIQUE INDEX NK_ML_FEATURE_GENERATION
ON ML_FEATURE_GENERATION (DATA_REFERENCIA, LANDMARK_WINDOW, SUMMARY_WINDOW)
TABLESPACE BDQ_001_IUUB PCTFREE 0 INITRANS 2 LOGGING NOPARALLEL COMPRESS ADVANCED HIGH;

-- Restricoes
ALTER TABLE ML_FEATURE_GENERATION ADD (
  -- PK_ML_FEATURE_GENERATION
  CONSTRAINT PK_ML_FEATURE_GENERATION PRIMARY KEY (ID_ML_FEATURE_GENERATION)
  USING INDEX PK_ML_FEATURE_GENERATION ENABLE VALIDATE,
  -- CK_ML_FEATURE_GENERATION_DATA_REFERENCIA
  CONSTRAINT CK_ML_FEATURE_GENERATION_DATA_REFERENCIA CHECK (
    DATA_REFERENCIA = TRUNC(DATA_REFERENCIA, 'MM')
  ) ENABLE VALIDATE,
  -- CK_ML_FEATURE_GENERATION_LANDMARK_WINDOW
  CONSTRAINT CK_ML_FEATURE_GENERATION_LANDMARK_WINDOW CHECK (
    LANDMARK_WINDOW BETWEEN 1 AND 120
  ) ENABLE VALIDATE,
  -- CK_ML_FEATURE_GENERATION_WINDOWS
  CONSTRAINT CK_ML_FEATURE_GENERATION_WINDOWS CHECK (
    SUMMARY_WINDOW <= LANDMARK_WINDOW
  ) ENABLE VALIDATE,
  -- CK_ML_FEATURE_GENERATION_LINEAGE_CONTRACT
  CONSTRAINT CK_ML_FEATURE_GENERATION_LINEAGE_CONTRACT CHECK (
    LINEAGE_CONTRACT IS JSON FORMAT JSON STRICT WITH UNIQUE KEYS
  ) ENABLE VALIDATE
);


-- ======================================================================================
-- ML_FEATURE_LINEAGE
-- ======================================================================================
/*
#' @title Criação da tabela ML_FEATURE_LINEAGE
#'
#' @description
#' Cria o registro das linhagens de features de cada geração: o contrato JSON e o script
#' de geração produzidos por cada função `GenerateFeatureLineage_*`.
#'
#' @details
#' `LINEAGE_NAME` corresponde ao sufixo da função de geração (ex.: `IM_ML_RFM` para
#' `GenerateFeatureLineage_IM_ML_RFM()`).
#'
#' Etapas:
#'
#' 1. Cria a tabela, com contrato e script em BLOB.
#' 1. Cria a chave primária por geração e nome da linhagem.
#' 1. Cria a FK para `ML_FEATURE_GENERATION`, sem exclusão em cascata.
#' 1. Cria as restrições de formato do nome e de JSON em `LINEAGE_CONTRACT` e em
#'     `LINEAGE_CONTENT`, que guarda as etapas (`steps`) de auditoria dos CTAS da lineage.
#'
#' `LINEAGE_QUERY` (CLOB) guarda o SQL de cada CTAS, com as bind variables no lugar das
#' datas. O texto é o mesmo em todos os meses e o `DEDUPLICATE` guarda uma única cópia;
#' por isso ele fica fora de `LINEAGE_CONTENT`, cuja auditoria muda a cada carga.
#'
#' Dependências: `ML_FEATURE_GENERATION`.
#'
#' Convenções do projeto:
#'
#' - Dados em `BDQ_001_DUUD` e índices em `BDQ_001_IUUB`; `LOGGING` em tabelas e LOBs.
#' - Chave estrangeira para tabela que não é `ML_*`: `RELY DISABLE NOVALIDATE`.
#' - Anotações `TABLE_ORIGIN`, `TABLE_ROLE` e `TABLE_LIFECYCLE` (Oracle 19.28 ou
#'     superior).
#'
#' @references
#' 1. ORACLE. *Oracle Database SQL Language Reference 19c*: CREATE TABLE.
#'     https://docs.oracle.com/en/database/oracle/oracle-database/19/sqlrf/CREATE-TABLE.html
#' 1. ORACLE. *Oracle Database New Features 19c*: Release Update 19.28.
#'     https://docs.oracle.com/en/database/oracle/oracle-database/19/newft/ru-19-28.html
#' 1. ORACLE. *Oracle Database SecureFiles and Large Objects Developer's Guide 19c*.
#'     https://docs.oracle.com/en/database/oracle/oracle-database/19/adlob/
#' 1. ORACLE. *Oracle Database JSON Developer's Guide 19c*.
#'     https://docs.oracle.com/en/database/oracle/oracle-database/19/adjsn/
#'
#' @md
#'
#' @author
#' {{< include /docs/authors.qmd >}}
*/

-- Criacao da tabela de linhagens de features
CREATE TABLE ML_FEATURE_LINEAGE (
  ID_ML_FEATURE_GENERATION      NUMBER(8) NOT NULL,
  LINEAGE_NAME                  VARCHAR2(60 BYTE) NOT NULL,
  DATA_REFERENCIA               DATE NOT NULL,
  LINEAGE_CONTRACT              BLOB NOT NULL,
  LINEAGE_CONTENT               BLOB NOT NULL,
  LINEAGE_QUERY                 CLOB NOT NULL,
  CONSTRAINT PK_ML_FEATURE_LINEAGE PRIMARY KEY (
    ID_ML_FEATURE_GENERATION, LINEAGE_NAME
  )
)
SEGMENT CREATION DEFERRED
ORGANIZATION HEAP
TABLESPACE BDQ_001_DUUD
PCTFREE 0
INITRANS 1
ANNOTATIONS (
  TABLE_ORIGIN    'PREDICTIVE_FACTORY',
  TABLE_ROLE      'LIBRARY',
  TABLE_LIFECYCLE 'ACTIVE'
)
STORAGE (
  BUFFER_POOL DEFAULT
  FLASH_CACHE DEFAULT
  CELL_FLASH_CACHE DEFAULT
)
LOGGING
NOCOMPRESS
NO INMEMORY
LOB (LINEAGE_CONTRACT) STORE AS SECUREFILE LOB_ML_FEATURE_LINEAGE_CONTRACT (
  TABLESPACE BDQ_001_DUUD
  DISABLE STORAGE IN ROW
  RETENTION AUTO
  DEDUPLICATE
  COMPRESS HIGH
  DECRYPT
  NOCACHE
  LOGGING
)
LOB (LINEAGE_CONTENT) STORE AS SECUREFILE LOB_ML_FEATURE_LINEAGE_CONTENT (
  TABLESPACE BDQ_001_DUUD
  DISABLE STORAGE IN ROW
  RETENTION AUTO
  DEDUPLICATE
  COMPRESS HIGH
  DECRYPT
  NOCACHE
  LOGGING
)
LOB (LINEAGE_QUERY) STORE AS SECUREFILE LOB_ML_FEATURE_LINEAGE_QUERY (
  TABLESPACE BDQ_001_DUUD
  DISABLE STORAGE IN ROW
  RETENTION AUTO
  DEDUPLICATE
  COMPRESS HIGH
  DECRYPT
  NOCACHE
  LOGGING
)
READ WRITE
NOCACHE
RESULT_CACHE (MODE DEFAULT)
NOPARALLEL
NOROWDEPENDENCIES
DISABLE ROW MOVEMENT;

-- FK_ML_FEATURE_LINEAGE_ID_ML_FEATURE_GENERATION
ALTER TABLE ML_FEATURE_LINEAGE ADD CONSTRAINT
FK_ML_FEATURE_LINEAGE_ID_ML_FEATURE_GENERATION FOREIGN KEY (ID_ML_FEATURE_GENERATION)
REFERENCES ML_FEATURE_GENERATION (ID_ML_FEATURE_GENERATION)
ENABLE VALIDATE;

-- CK_ML_FEATURE_LINEAGE_NAME
ALTER TABLE ML_FEATURE_LINEAGE ADD CONSTRAINT
CK_ML_FEATURE_LINEAGE_NAME CHECK (
  REGEXP_LIKE(LINEAGE_NAME, '^[a-zA-Z][a-zA-Z0-9_\.]*([_][a-zA-Z0-9_\.]+)*$')
) ENABLE VALIDATE;

-- CK_ML_FEATURE_LINEAGE_CONTRACT
ALTER TABLE ML_FEATURE_LINEAGE ADD CONSTRAINT
CK_ML_FEATURE_LINEAGE_CONTRACT CHECK (
  LINEAGE_CONTRACT IS JSON FORMAT JSON STRICT WITH UNIQUE KEYS
) ENABLE VALIDATE;

-- CK_ML_FEATURE_LINEAGE_CONTENT
ALTER TABLE ML_FEATURE_LINEAGE ADD CONSTRAINT
CK_ML_FEATURE_LINEAGE_CONTENT CHECK (
  LINEAGE_CONTENT IS JSON FORMAT JSON STRICT WITH UNIQUE KEYS
) ENABLE VALIDATE;


-- ======================================================================================
-- ML_FEATURE_STORE
-- ======================================================================================
/*
#' @title Criação da tabela ML_FEATURE_STORE
#'
#' @description
#' Cria a feature store do predictive.factory: os valores das features por geração, data
#' de referência e cliente, reutilizáveis por diferentes modelos preditivos.
#'
#' @details
#' As 109 colunas de features mantêm o nome entre aspas, idêntico ao nome usado no modelo
#' XGBoost. A tabela é particionada por mês (`DATA_REFERENCIA`) e subparticionada por hash
#' do cliente (`SEQUENCIA_CLIENTE`), no mesmo esquema de `ML_MODEL_TARGET` e
#' `ML_MODEL_PREDICTION`, o que permite junções partição a partição.
#'
#' Etapas:
#'
#' 1. Cria a tabela particionada.
#' 1. Cria o índice local e a chave primária por geração, data de referência e cliente.
#' 1. Cria a FK para `ML_FEATURE_GENERATION` e as FKs `RELY` para as tabelas corporativas
#'     `CLIENTE`, `ESTADO_CIVIL` e `NIVEL_ESCOLARIDADE`. A feature `Vf4Sureg` guarda o
#'     nome da superintendência regional (`SUREG.NOME_SUREG`), e não o código, por isso
#'     não possui FK.
#' 1. Cria as restrições de domínio das features.
#'
#' Dependências: `ML_FEATURE_GENERATION`; tabelas corporativas `CLIENTE`, `ESTADO_CIVIL`
#' e `NIVEL_ESCOLARIDADE`.
#'
#' Convenções do projeto:
#'
#' - Dados em `BDQ_001_DUUD` e índices em `BDQ_001_IUUB`; `LOGGING` em tabelas e LOBs.
#' - Chave estrangeira para tabela que não é `ML_*`: `RELY DISABLE NOVALIDATE`.
#' - Anotações `TABLE_ORIGIN`, `TABLE_ROLE` e `TABLE_LIFECYCLE` (Oracle 19.28 ou
#'     superior).
#'
#' @references
#' 1. ORACLE. *Oracle Database SQL Language Reference 19c*: CREATE TABLE.
#'     https://docs.oracle.com/en/database/oracle/oracle-database/19/sqlrf/CREATE-TABLE.html
#' 1. ORACLE. *Oracle Database New Features 19c*: Release Update 19.28.
#'     https://docs.oracle.com/en/database/oracle/oracle-database/19/newft/ru-19-28.html
#' 1. ORACLE. *Oracle Database VLDB and Partitioning Guide 19c*.
#'     https://docs.oracle.com/en/database/oracle/oracle-database/19/vldbg/
#'
#' @md
#'
#' @author
#' {{< include /docs/authors.qmd >}}
*/

-- Criacao da tabela particionada da feature store
CREATE TABLE ML_FEATURE_STORE (
  -- Primary key
  ID_ML_FEATURE_GENERATION                   NUMBER(8) NOT NULL,
  DATA_REFERENCIA                            DATE NOT NULL,
  SEQUENCIA_CLIENTE                          NUMBER(9) NOT NULL,
-- Features
  "AgenciaDigital"                           NUMBER(1),
  "CicloVida"                                NUMBER(2),
  "CreditoTomadoBanrisul"                    NUMBER(16, 2),
  "CreditoTomadoSFN"                         NUMBER(16, 2),
  "EstadoCivil"                              NUMBER(1),
  "Idade"                                    NUMBER(3),
  "MaturidadeDigital"                        NUMBER(1),
  "Montante_BAN"                             NUMBER(16, 2),
  "Montante_BAN_CARTAO"                      NUMBER(16, 2),
  "Montante_BAN_CHEQUE_ESPECIAL"             NUMBER(16, 2),
  "Montante_BAN_EMPRESTIMO"                  NUMBER(16, 2),
  "Montante_BAN_FINANCIAMENTO"               NUMBER(16, 2),
  "Montante_BAN_IMOBILIARIO"                 NUMBER(16, 2),
  "Montante_BAN_LIMITE"                      NUMBER(16, 2),
  "Montante_BAN_OUTROS"                      NUMBER(16, 2),
  "Montante_SFN"                             NUMBER(16, 2),
  "Montante_SFN_CARTAO"                      NUMBER(16, 2),
  "Montante_SFN_CHEQUE_ESPECIAL"             NUMBER(16, 2),
  "Montante_SFN_EMPRESTIMO"                  NUMBER(16, 2),
  "Montante_SFN_FINANCIAMENTO"               NUMBER(16, 2),
  "Montante_SFN_IMOBILIARIO"                 NUMBER(16, 2),
  "Montante_SFN_LIMITE"                      NUMBER(16, 2),
  "Montante_SFN_OUTROS"                      NUMBER(16, 2),
  "NivelEscolaridade"                        NUMBER(2),
  "QtdInstituicoesOUTRAS"                    NUMBER(4),
  "QtdInstituicoesSFN"                       NUMBER(4),
  "QtdOperacoesSFN"                          NUMBER(4),
  "RazaoCreditoTomado"                       NUMBER(7, 6),
  "Segmento"                                 VARCHAR2(20 BYTE),
  "SegmentoComercial"                        NUMBER(2),
  "Sexo"                                     VARCHAR2(1 BYTE),
  "ShareOfWallet_CARTAO"                     NUMBER(7, 6),
  "ShareOfWallet_CHEQUE_ESPECIAL"            NUMBER(7, 6),
  "ShareOfWallet_EMPRESTIMO"                 NUMBER(7, 6),
  "ShareOfWallet_FINANCIAMENTO"              NUMBER(7, 6),
  "ShareOfWallet_GERAL"                      NUMBER(7, 6),
  "ShareOfWallet_IMOBILIARIO"                NUMBER(7, 6),
  "ShareOfWallet_LIMITE"                     NUMBER(7, 6),
  "ShareOfWallet_OUTROS"                     NUMBER(7, 6),
  "TempoCoorte"                              NUMBER(3),
  "TipoCliente"                              VARCHAR2(2 BYTE),
  "Ve2FunciBanrisul"                         NUMBER(1),
  "Ve6ValorFolhaPgto"                        NUMBER(16, 2),
  "Ve6ValorRendimento"                       NUMBER(16, 2),
  "VegClassificacaoRisco"                    NUMBER(2),
  "VegFuncPublico"                           NUMBER(1),
  "VegLimiteCalculado"                       NUMBER(16, 2),
  "VegLimiteCartao"                          NUMBER(16, 2),
  "VegLimiteFinal"                           NUMBER(16, 2),
  "VegLimiteMaximo"                          NUMBER(16, 2),
  "VegPerfilCliente"                         VARCHAR2(4),
  "VegTemCredito"                            NUMBER(1),
  "VegTotScore"                              NUMBER(2, 2),
  "VeiIndFolhaBcoAtu"                        NUMBER(1),
  "VekCreditoTomadoBanrisul_Ori"             NUMBER(16, 2),
  "VekPossuiCreditoLiquidacao"               NUMBER(1),
  "VelCreditoTomadoSFN_Ori"                  NUMBER(16, 2),
  "VepLimiteConta"                           NUMBER(16, 2),
  "VeqCaptacaoIncidencia"                    NUMBER(1),
  "VeqCaptacaoQtdReducao"                    NUMBER(2),
  "VeqCaptacaoRecencia"                      NUMBER(2),
  "VeqCaptacaoSaldo"                         NUMBER(16, 2),
  "VeqCreditoIncidencia"                     NUMBER(1),
  "VeqCreditoQtdReducao"                     NUMBER(2),
  "VeqCreditoRecencia"                       NUMBER(2),
  "VeqCreditoSaldo"                          NUMBER(16, 2),
  "VeqDebitoAutomatico"                      NUMBER(1),
  "VeqFreqMensalAcumulada"                   NUMBER(3),
  "VeqFreqMensalAcumuladaCaptacao"           NUMBER(3),
  "VeqFreqMensalAcumuladaCaptacaoRelativa"   NUMBER(7, 6),
  "VeqFreqMensalAcumuladaCompraUso"          NUMBER(3),
  "VeqFreqMensalAcumuladaCompraUsoRelativa"  NUMBER(7, 6),
  "VeqFreqMensalAcumuladaCredito"            NUMBER(3),
  "VeqFreqMensalAcumuladaCreditoRelativa"    NUMBER(7, 6),
  "VeqFreqMensalAcumuladaRelativa"           NUMBER(7, 6),
  "VeqIncidenciaCompra"                      NUMBER(1),
  "VeqPossuiComposicaoDivida"                NUMBER(1),
  "VeqQtdTransacoesMensaisUnica"             NUMBER(6),
  "VeqRecenciaCompra"                        NUMBER(2),
  "VeqSaldoVeqSaldoContaCorrente"            NUMBER(16, 2),
  "VeqSaldoVeqSaldoPoupanca"                 NUMBER(16, 2),
  "VeqTemCartaoCredito"                      NUMBER(1),
  "VeqUsaCartaoCredito"                      NUMBER(1),
  "VeqVolumeTransacoesMensaisTotal"          NUMBER(16, 2),
  "VerQtdProdutos"                           NUMBER(2),
  "VerSdMensalVlrMc"                         NUMBER(16, 2),
  "VerTotalMensalVlrEfetivo"                 NUMBER(16, 2),
  "VerTotalMensalVlrMc"                      NUMBER(16, 2),
  "VewQtdDebitoAutomatico"                   NUMBER(2),
  "Vf4Categoria"                             VARCHAR2(1 BYTE),
  "Vf4Sureg"                                 VARCHAR2(60),
  "VfpIncidenciaCompraUso"                   NUMBER(1),
  "VfpQtdDigitalConsulta"                    NUMBER(4),
  "VfpQtdDigitalFinanceiro"                  NUMBER(4),
  "VfpRecenciaCompraUso"                     NUMBER(2),
  "Vh4PossuiPortabilidadeSalarioSaida"       NUMBER(1),
  "Vh4TipoPortabilidadeSalario_E"            NUMBER(1),
  "Vh4TipoPortabilidadeSalario_ES"           NUMBER(1),
  "Vh4TipoPortabilidadeSalario_S"            NUMBER(1),
  "Vh4ValorLiquidoPortabilidadeSalarioSaida" NUMBER(16, 2),
  "Vh4ValorPortabilidadeSalarioEntrada"      NUMBER(16, 2),
  "Vh4ValorPortabilidadeSalarioSaida"        NUMBER(16, 2),
  "Vh5PossuiPortabilidadeCreditoSaida"       NUMBER(1),
  "Vh5TipoPortabilidadeCredito_E"            NUMBER(1),
  "Vh5TipoPortabilidadeCredito_ES"           NUMBER(1),
  "Vh5TipoPortabilidadeCredito_S"            NUMBER(1),
  "Vh5ValorLiquidoPortabilidadeCreditoSaida" NUMBER(16, 2),
  "Vh5ValorPortabilidadeCreditoEntrada"      NUMBER(16, 2),
  "Vh5ValorPortabilidadeCreditoSaida"        NUMBER(16, 2)
)
SEGMENT CREATION DEFERRED
ORGANIZATION HEAP
TABLESPACE BDQ_001_DUUD
PCTFREE 0
INITRANS 1
STORAGE (
  BUFFER_POOL DEFAULT
  FLASH_CACHE DEFAULT
  CELL_FLASH_CACHE DEFAULT
)
LOGGING
ROW STORE COMPRESS ADVANCED
NO INMEMORY
ANNOTATIONS (
  TABLE_ORIGIN    'PREDICTIVE_FACTORY',
  TABLE_ROLE      'ANALYTICS',
  TABLE_LIFECYCLE 'ACTIVE'
)
READ WRITE
INDEXING ON
PARTITION BY RANGE (DATA_REFERENCIA) INTERVAL (NUMTOYMINTERVAL(1, 'MONTH'))
SUBPARTITION BY HASH (SEQUENCIA_CLIENTE) SUBPARTITIONS 16
(PARTITION P_ML_FEATURE_STORE_DATA_REFERENCIA_LEGACY VALUES LESS THAN (DATE '2000-01-01'))
CLUSTERING BY LINEAR ORDER (
  ID_ML_FEATURE_GENERATION,
  SEQUENCIA_CLIENTE
) YES ON LOAD YES ON DATA MOVEMENT WITHOUT MATERIALIZED ZONEMAP
NOCACHE
RESULT_CACHE (MODE DEFAULT)
PARALLEL
NOROWDEPENDENCIES
DISABLE ROW MOVEMENT;

-- Primary Key
CREATE UNIQUE INDEX PK_ML_FEATURE_STORE
ON ML_FEATURE_STORE (ID_ML_FEATURE_GENERATION, DATA_REFERENCIA, SEQUENCIA_CLIENTE)
LOCAL TABLESPACE BDQ_001_IUUB PCTFREE 0 INITRANS 2 LOGGING NOPARALLEL COMPRESS ADVANCED HIGH;

ALTER TABLE ML_FEATURE_STORE ADD
CONSTRAINT PK_ML_FEATURE_STORE PRIMARY KEY
(ID_ML_FEATURE_GENERATION, DATA_REFERENCIA, SEQUENCIA_CLIENTE)
USING INDEX PK_ML_FEATURE_STORE ENABLE VALIDATE;

-- Foreign Key ID_ML_FEATURE_GENERATION (indice atendido pela coluna inicial da PK)
ALTER TABLE ML_FEATURE_STORE ADD
CONSTRAINT FK_ML_FEATURE_STORE_ID_ML_FEATURE_GENERATION FOREIGN KEY (ID_ML_FEATURE_GENERATION)
REFERENCES ML_FEATURE_GENERATION (ID_ML_FEATURE_GENERATION) ENABLE VALIDATE;

-- Foreign Key SEQUENCIA_CLIENTE (tabela corporativa)
ALTER TABLE ML_FEATURE_STORE ADD
CONSTRAINT FK_ML_FEATURE_STORE_SEQUENCIA_CLIENTE FOREIGN KEY (SEQUENCIA_CLIENTE)
REFERENCES CLIENTE (SEQUENCIA_CLIENTE) RELY DISABLE NOVALIDATE;

-- Foreign Key "EstadoCivil" (tabela corporativa)
ALTER TABLE ML_FEATURE_STORE ADD
CONSTRAINT FK_ML_FEATURE_STORE_ESTADO_CIVIL FOREIGN KEY ("EstadoCivil")
REFERENCES ESTADO_CIVIL (COD_ESTADO_CIVIL) RELY DISABLE NOVALIDATE;

-- Foreign Key "NivelEscolaridade" (tabela corporativa)
ALTER TABLE ML_FEATURE_STORE ADD
CONSTRAINT FK_ML_FEATURE_STORE_NIVEL_ESCOLARIDADE FOREIGN KEY ("NivelEscolaridade")
REFERENCES NIVEL_ESCOLARIDADE (COD_NIVEL_ESCOLARIDADE) RELY DISABLE NOVALIDATE;

-- CK_ML_FEATURE_STORE_DATA_REFERENCIA
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_DATA_REFERENCIA CHECK (
  "DATA_REFERENCIA" = TRUNC("DATA_REFERENCIA", 'MM')
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_SEQUENCIA_CLIENTE
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_SEQUENCIA_CLIENTE CHECK (
   "SEQUENCIA_CLIENTE" > 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_ESTADOCIVIL
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_ESTADOCIVIL CHECK (
   "EstadoCivil" BETWEEN 1 AND 7
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_IDADE
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_IDADE CHECK (
   "Idade" BETWEEN 0 AND 140
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_MATURIDADEDIGITAL
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_MATURIDADEDIGITAL CHECK (
   "MaturidadeDigital" BETWEEN 1 AND 4
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_NIVELESCOLARIDADE
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_NIVELESCOLARIDADE CHECK (
   "NivelEscolaridade" BETWEEN 1 AND 29
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_SEGMENTO
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_SEGMENTO CHECK (
   "Segmento" IN (
      'AFI_Tomador_Superior', 'AFI_Tomador', 'AFI_Ambos', 'AFI_Investidor', 'AFI_Neutro',
      'PER_Tomador_Superior', 'PER_Tomador', 'PER_Ambos', 'PER_Investidor', 'PER_Neutro',
      'VAR_Tomador_Superior', 'VAR_Tomador', 'VAR_Ambos', 'VAR_Investidor', 'VAR_Neutro'
   )
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_SEGMENTOCOMERCIAL
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_SEGMENTOCOMERCIAL CHECK (
   "SegmentoComercial" IN (51, 53, 54)
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_SEXO
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_SEXO CHECK (
   "Sexo" IN ('F', 'M')
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VF4CATEGORIA
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VF4CATEGORIA CHECK (
   "Vf4Categoria" IN ('A', 'B', 'C', 'D', 'E', 'F')
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_TIPOCLIENTE
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_TIPOCLIENTE CHECK (
   "TipoCliente" IN ('GC', 'ON', 'PL', 'OU')
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VEGCLASSIFICACAORISCO
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VEGCLASSIFICACAORISCO CHECK (
   "VegClassificacaoRisco" BETWEEN 1 AND 12 OR "VegClassificacaoRisco" = 99
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VEGPERFILCLIENTE
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VEGPERFILCLIENTE CHECK (
   LENGTH("VegPerfilCliente") = 4 AND "VegPerfilCliente" BETWEEN '1001' AND '2999'
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VF4SUREG
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VF4SUREG CHECK (
   "Vf4Sureg" IN (
      'NAO_IDENTIFICADA', 'DIRECAO_GERAL', 'SUREG_SUL', 'SUREG_SERRA',
      'SUREG_CENTRO', 'SUREG_FRONTEIRA', 'SUREG_NOROESTE', 'SUREG_ALTO_URUGUAI',
      'SUREG_LESTE', 'SUREG_GESTAO_DG', 'SUREG_PORTO_ALEGRE', 'SUREG_OUTROS_ESTADOS',
      'AGENCIA_DIGITAL', 'SUREG_POA_CENTRO_SUL', 'COM_CORPORATIVO', 'SUREG_SEDE'
   )
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_AGENCIADIGITAL
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_AGENCIADIGITAL CHECK (
   "AgenciaDigital" IN (0, 1)
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VE2FUNCIBANRISUL
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VE2FUNCIBANRISUL CHECK (
   "Ve2FunciBanrisul" IN (0, 1)
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VEGFUNCPUBLICO
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VEGFUNCPUBLICO CHECK (
   "VegFuncPublico" IN (0, 1)
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VEGTEMCREDITO
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VEGTEMCREDITO CHECK (
   "VegTemCredito" IN (0, 1)
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VEIINDFOLHABCOATU
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VEIINDFOLHABCOATU CHECK (
   "VeiIndFolhaBcoAtu" IN (0, 1)
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VEKPOSSUICREDITOLIQUIDACAO
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VEKPOSSUICREDITOLIQUIDACAO CHECK (
   "VekPossuiCreditoLiquidacao" IN (0, 1)
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VEQCAPTACAOINCIDENCIA
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VEQCAPTACAOINCIDENCIA CHECK (
   "VeqCaptacaoIncidencia" IN (0, 1)
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VEQCREDITOINCIDENCIA
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VEQCREDITOINCIDENCIA CHECK (
   "VeqCreditoIncidencia" IN (0, 1)
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VEQDEBITOAUTOMATICO
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VEQDEBITOAUTOMATICO CHECK (
   "VeqDebitoAutomatico" IN (0, 1)
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VEQINCIDENCIACOMPRA
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VEQINCIDENCIACOMPRA CHECK (
   "VeqIncidenciaCompra" IN (0, 1)
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VEQPOSSUICOMPOSICAODIVIDA
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VEQPOSSUICOMPOSICAODIVIDA CHECK (
   "VeqPossuiComposicaoDivida" IN (0, 1)
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VEQTEMCARTAOCREDITO
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VEQTEMCARTAOCREDITO CHECK (
   "VeqTemCartaoCredito" IN (0, 1)
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VEQUSACARTAOCREDITO
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VEQUSACARTAOCREDITO CHECK (
   "VeqUsaCartaoCredito" IN (0, 1)
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VFPINCIDENCIACOMPRAUSO
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VFPINCIDENCIACOMPRAUSO CHECK (
   "VfpIncidenciaCompraUso" IN (0, 1)
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VH4POSSUIPORTABILIDADESALARIOSAIDA
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VH4POSSUIPORTABILIDADESALARIOSAIDA CHECK (
   "Vh4PossuiPortabilidadeSalarioSaida" IN (0, 1)
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VH4TIPOPORTABILIDADESALARIO_E
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VH4TIPOPORTABILIDADESALARIO_E CHECK (
   "Vh4TipoPortabilidadeSalario_E" IN (0, 1)
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VH4TIPOPORTABILIDADESALARIO_ES
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VH4TIPOPORTABILIDADESALARIO_ES CHECK (
   "Vh4TipoPortabilidadeSalario_ES" IN (0, 1)
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VH4TIPOPORTABILIDADESALARIO_S
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VH4TIPOPORTABILIDADESALARIO_S CHECK (
   "Vh4TipoPortabilidadeSalario_S" IN (0, 1)
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VH5POSSUIPORTABILIDADECREDITOSAIDA
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VH5POSSUIPORTABILIDADECREDITOSAIDA CHECK (
   "Vh5PossuiPortabilidadeCreditoSaida" IN (0, 1)
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VH5TIPOPORTABILIDADECREDITO_E
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VH5TIPOPORTABILIDADECREDITO_E CHECK (
   "Vh5TipoPortabilidadeCredito_E" IN (0, 1)
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VH5TIPOPORTABILIDADECREDITO_ES
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VH5TIPOPORTABILIDADECREDITO_ES CHECK (
   "Vh5TipoPortabilidadeCredito_ES" IN (0, 1)
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VH5TIPOPORTABILIDADECREDITO_S
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VH5TIPOPORTABILIDADECREDITO_S CHECK (
   "Vh5TipoPortabilidadeCredito_S" IN (0, 1)
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_CICLOVIDA
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_CICLOVIDA CHECK (
   "CicloVida" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_QTDINSTITUICOESOUTRAS
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_QTDINSTITUICOESOUTRAS CHECK (
   "QtdInstituicoesOUTRAS" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_QTDINSTITUICOESSFN
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_QTDINSTITUICOESSFN CHECK (
   "QtdInstituicoesSFN" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_QTDOPERACOESSFN
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_QTDOPERACOESSFN CHECK (
   "QtdOperacoesSFN" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_TEMPOCOORTE
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_TEMPOCOORTE CHECK (
   "TempoCoorte" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VEQCAPTACAOQTDREDUCAO
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VEQCAPTACAOQTDREDUCAO CHECK (
   "VeqCaptacaoQtdReducao" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VEQCAPTACAORECENCIA
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VEQCAPTACAORECENCIA CHECK (
   "VeqCaptacaoRecencia" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VEQCREDITOQTDREDUCAO
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VEQCREDITOQTDREDUCAO CHECK (
   "VeqCreditoQtdReducao" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VEQCREDITORECENCIA
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VEQCREDITORECENCIA CHECK (
   "VeqCreditoRecencia" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VEQFREQMENSALACUMULADA
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VEQFREQMENSALACUMULADA CHECK (
   "VeqFreqMensalAcumulada" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VEQFREQMENSALACUMULADACAPTACAO
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VEQFREQMENSALACUMULADACAPTACAO CHECK (
   "VeqFreqMensalAcumuladaCaptacao" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VEQFREQMENSALACUMULADACOMPRAUSO
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VEQFREQMENSALACUMULADACOMPRAUSO CHECK (
   "VeqFreqMensalAcumuladaCompraUso" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VEQFREQMENSALACUMULADACREDITO
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VEQFREQMENSALACUMULADACREDITO CHECK (
   "VeqFreqMensalAcumuladaCredito" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VEQQTDTRANSACOESMENSAISUNICA
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VEQQTDTRANSACOESMENSAISUNICA CHECK (
   "VeqQtdTransacoesMensaisUnica" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VEQRECENCIACOMPRA
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VEQRECENCIACOMPRA CHECK (
   "VeqRecenciaCompra" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VERQTDPRODUTOS
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VERQTDPRODUTOS CHECK (
   "VerQtdProdutos" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VEWQTDDEBITOAUTOMATICO
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VEWQTDDEBITOAUTOMATICO CHECK (
   "VewQtdDebitoAutomatico" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VFPQTDDIGITALCONSULTA
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VFPQTDDIGITALCONSULTA CHECK (
   "VfpQtdDigitalConsulta" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VFPQTDDIGITALFINANCEIRO
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VFPQTDDIGITALFINANCEIRO CHECK (
   "VfpQtdDigitalFinanceiro" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VFPRECENCIACOMPRAUSO
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VFPRECENCIACOMPRAUSO CHECK (
   "VfpRecenciaCompraUso" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_CREDITOTOMADOBANRISUL
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_CREDITOTOMADOBANRISUL CHECK (
   "CreditoTomadoBanrisul" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_CREDITOTOMADOSFN
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_CREDITOTOMADOSFN CHECK (
   "CreditoTomadoSFN" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_MONTANTE_BAN
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_MONTANTE_BAN CHECK (
   "Montante_BAN" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_MONTANTE_BAN_CARTAO
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_MONTANTE_BAN_CARTAO CHECK (
   "Montante_BAN_CARTAO" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_MONTANTE_BAN_CHEQUE_ESPECIAL
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_MONTANTE_BAN_CHEQUE_ESPECIAL CHECK (
   "Montante_BAN_CHEQUE_ESPECIAL" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_MONTANTE_BAN_EMPRESTIMO
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_MONTANTE_BAN_EMPRESTIMO CHECK (
   "Montante_BAN_EMPRESTIMO" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_MONTANTE_BAN_FINANCIAMENTO
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_MONTANTE_BAN_FINANCIAMENTO CHECK (
   "Montante_BAN_FINANCIAMENTO" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_MONTANTE_BAN_IMOBILIARIO
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_MONTANTE_BAN_IMOBILIARIO CHECK (
   "Montante_BAN_IMOBILIARIO" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_MONTANTE_BAN_LIMITE
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_MONTANTE_BAN_LIMITE CHECK (
   "Montante_BAN_LIMITE" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_MONTANTE_BAN_OUTROS
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_MONTANTE_BAN_OUTROS CHECK (
   "Montante_BAN_OUTROS" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_MONTANTE_SFN
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_MONTANTE_SFN CHECK (
   "Montante_SFN" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_MONTANTE_SFN_CARTAO
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_MONTANTE_SFN_CARTAO CHECK (
   "Montante_SFN_CARTAO" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_MONTANTE_SFN_CHEQUE_ESPECIAL
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_MONTANTE_SFN_CHEQUE_ESPECIAL CHECK (
   "Montante_SFN_CHEQUE_ESPECIAL" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_MONTANTE_SFN_EMPRESTIMO
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_MONTANTE_SFN_EMPRESTIMO CHECK (
   "Montante_SFN_EMPRESTIMO" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_MONTANTE_SFN_FINANCIAMENTO
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_MONTANTE_SFN_FINANCIAMENTO CHECK (
   "Montante_SFN_FINANCIAMENTO" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_MONTANTE_SFN_IMOBILIARIO
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_MONTANTE_SFN_IMOBILIARIO CHECK (
   "Montante_SFN_IMOBILIARIO" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_MONTANTE_SFN_LIMITE
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_MONTANTE_SFN_LIMITE CHECK (
   "Montante_SFN_LIMITE" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_MONTANTE_SFN_OUTROS
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_MONTANTE_SFN_OUTROS CHECK (
   "Montante_SFN_OUTROS" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VE6VALORFOLHAPGTO
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VE6VALORFOLHAPGTO CHECK (
   "Ve6ValorFolhaPgto" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VEGLIMITECALCULADO
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VEGLIMITECALCULADO CHECK (
   "VegLimiteCalculado" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VEGLIMITECARTAO
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VEGLIMITECARTAO CHECK (
   "VegLimiteCartao" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VEGLIMITEFINAL
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VEGLIMITEFINAL CHECK (
   "VegLimiteFinal" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VEGLIMITEMAXIMO
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VEGLIMITEMAXIMO CHECK (
   "VegLimiteMaximo" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VEKCREDITOTOMADOBANRISUL_ORI
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VEKCREDITOTOMADOBANRISUL_ORI CHECK (
   "VekCreditoTomadoBanrisul_Ori" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VELCREDITOTOMADOSFN_ORI
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VELCREDITOTOMADOSFN_ORI CHECK (
   "VelCreditoTomadoSFN_Ori" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VEPLIMITECONTA
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VEPLIMITECONTA CHECK (
   "VepLimiteConta" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VEQCAPTACAOSALDO
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VEQCAPTACAOSALDO CHECK (
   "VeqCaptacaoSaldo" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VEQCREDITOSALDO
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VEQCREDITOSALDO CHECK (
   "VeqCreditoSaldo" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VEQSALDOVEQSALDOCONTACORRENTE
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VEQSALDOVEQSALDOCONTACORRENTE CHECK (
   "VeqSaldoVeqSaldoContaCorrente" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VEQSALDOVEQSALDOPOUPANCA
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VEQSALDOVEQSALDOPOUPANCA CHECK (
   "VeqSaldoVeqSaldoPoupanca" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VERSDMENSALVLRMC
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VERSDMENSALVLRMC CHECK (
   "VerSdMensalVlrMc" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VERTOTALMENSALVLREFETIVO
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VERTOTALMENSALVLREFETIVO CHECK (
   "VerTotalMensalVlrEfetivo" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VH4VALORPORTABILIDADESALARIOENTRADA
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VH4VALORPORTABILIDADESALARIOENTRADA CHECK (
   "Vh4ValorPortabilidadeSalarioEntrada" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VH4VALORPORTABILIDADESALARIOSAIDA
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VH4VALORPORTABILIDADESALARIOSAIDA CHECK (
   "Vh4ValorPortabilidadeSalarioSaida" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VH5VALORPORTABILIDADECREDITOENTRADA
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VH5VALORPORTABILIDADECREDITOENTRADA CHECK (
   "Vh5ValorPortabilidadeCreditoEntrada" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VH5VALORPORTABILIDADECREDITOSAIDA
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VH5VALORPORTABILIDADECREDITOSAIDA CHECK (
   "Vh5ValorPortabilidadeCreditoSaida" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_RAZAOCREDITOTOMADO
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_RAZAOCREDITOTOMADO CHECK (
   "RazaoCreditoTomado" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_SHAREOFWALLET_CARTAO
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_SHAREOFWALLET_CARTAO CHECK (
   "ShareOfWallet_CARTAO" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_SHAREOFWALLET_CHEQUE_ESPECIAL
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_SHAREOFWALLET_CHEQUE_ESPECIAL CHECK (
   "ShareOfWallet_CHEQUE_ESPECIAL" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_SHAREOFWALLET_EMPRESTIMO
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_SHAREOFWALLET_EMPRESTIMO CHECK (
   "ShareOfWallet_EMPRESTIMO" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_SHAREOFWALLET_FINANCIAMENTO
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_SHAREOFWALLET_FINANCIAMENTO CHECK (
   "ShareOfWallet_FINANCIAMENTO" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_SHAREOFWALLET_GERAL
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_SHAREOFWALLET_GERAL CHECK (
   "ShareOfWallet_GERAL" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_SHAREOFWALLET_IMOBILIARIO
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_SHAREOFWALLET_IMOBILIARIO CHECK (
   "ShareOfWallet_IMOBILIARIO" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_SHAREOFWALLET_LIMITE
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_SHAREOFWALLET_LIMITE CHECK (
   "ShareOfWallet_LIMITE" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_SHAREOFWALLET_OUTROS
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_SHAREOFWALLET_OUTROS CHECK (
   "ShareOfWallet_OUTROS" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VEGTOTSCORE
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VEGTOTSCORE CHECK (
   "VegTotScore" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VEQFREQMENSALACUMULADACAPTACAORELATIVA
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VEQFREQMENSALACUMULADACAPTACAORELATIVA CHECK (
   "VeqFreqMensalAcumuladaCaptacaoRelativa" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VEQFREQMENSALACUMULADACOMPRAUSORELATIVA
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VEQFREQMENSALACUMULADACOMPRAUSORELATIVA CHECK (
   "VeqFreqMensalAcumuladaCompraUsoRelativa" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VEQFREQMENSALACUMULADACREDITORELATIVA
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VEQFREQMENSALACUMULADACREDITORELATIVA CHECK (
   "VeqFreqMensalAcumuladaCreditoRelativa" >= 0
) ENABLE VALIDATE;

-- CK_ML_FEATURE_STORE_VEQFREQMENSALACUMULADARELATIVA
ALTER TABLE ML_FEATURE_STORE ADD CONSTRAINT 
CK_ML_FEATURE_STORE_VEQFREQMENSALACUMULADARELATIVA CHECK (
   "VeqFreqMensalAcumuladaRelativa" >= 0
) ENABLE VALIDATE;


-- ======================================================================================
-- ML_MODEL_REGISTRY
-- ======================================================================================
/*
#' @title Criação da tabela ML_MODEL_REGISTRY
#'
#' @description
#' Cria o registro central de modelos preditivos do predictive.factory: um modelo por
#' geração de features de treino, horizonte de predição e alvo.
#'
#' @details
#' `DATA_REFERENCIA` é o último mês com dados do alvo e corresponde à data da geração de
#' treino somada a `PREDICTION_HORIZON` meses; essa regra envolve duas tabelas e é
#' garantida pelo código R. Exemplo: com `DATA_REFERENCIA` 2026-11-01 e horizonte de 3
#' meses, os eventos positivos ficam entre 2026-09-01 e 2026-11-30 e as features de treino
#' vêm da geração de 2026-08-01.
#'
#' Etapas:
#'
#' 1. Cria a tabela, com identificador gerado pelo banco (`ORDER`).
#' 1. Cria os índices da chave primária e da chave natural (`ID_ML_FEATURE_GENERATION`,
#'     `PREDICTION_HORIZON`, `TARGET_MODEL`).
#' 1. Cria a chave primária, a FK para `ML_FEATURE_GENERATION` e as restrições de domínio,
#'     inclusive orquestrador (`TARGETS`, `HAMILTON`) e linguagem de execução.
#'
#' Dependências: `ML_FEATURE_GENERATION`.
#'
#' Convenções do projeto:
#'
#' - Dados em `BDQ_001_DUUD` e índices em `BDQ_001_IUUB`; `LOGGING` em tabelas e LOBs.
#' - Chave estrangeira para tabela que não é `ML_*`: `RELY DISABLE NOVALIDATE`.
#' - Anotações `TABLE_ORIGIN`, `TABLE_ROLE` e `TABLE_LIFECYCLE` (Oracle 19.28 ou
#'     superior).
#'
#' @references
#' 1. ORACLE. *Oracle Database SQL Language Reference 19c*: CREATE TABLE.
#'     https://docs.oracle.com/en/database/oracle/oracle-database/19/sqlrf/CREATE-TABLE.html
#' 1. ORACLE. *Oracle Database New Features 19c*: Release Update 19.28.
#'     https://docs.oracle.com/en/database/oracle/oracle-database/19/newft/ru-19-28.html
#'
#' @md
#'
#' @author
#' {{< include /docs/authors.qmd >}}
*/

-- Criacao da tabela de registro de modelos
CREATE TABLE ML_MODEL_REGISTRY (
  ID_ML_MODEL_REGISTRY             NUMBER(8) NOT NULL,
  DATA_REFERENCIA                  DATE NOT NULL,
  ID_ML_FEATURE_GENERATION         NUMBER(8) NOT NULL,
  PREDICTION_HORIZON               NUMBER(2) NOT NULL,
  TARGET_MODEL                     VARCHAR2(50 BYTE) NOT NULL,
  ORCHESTRATOR                     VARCHAR2(10 BYTE) NOT NULL,
  RUNTIME_LANGUAGE                 VARCHAR2(10 BYTE) NOT NULL,
  CREATED_AT                       TIMESTAMP(6) WITH TIME ZONE DEFAULT ON NULL SYSTIMESTAMP NOT NULL
)
SEGMENT CREATION DEFERRED
ORGANIZATION HEAP
TABLESPACE BDQ_001_DUUD
PCTFREE 0
INITRANS 1
STORAGE (
  BUFFER_POOL DEFAULT
  FLASH_CACHE DEFAULT
  CELL_FLASH_CACHE DEFAULT
)
LOGGING
ROW STORE COMPRESS ADVANCED
NO INMEMORY
ANNOTATIONS (
  TABLE_ORIGIN    'PREDICTIVE_FACTORY',
  TABLE_ROLE      'MODEL_OUTPUT',
  TABLE_LIFECYCLE 'ACTIVE'
)
READ WRITE
INDEXING ON
CLUSTERING BY LINEAR ORDER (
  ID_ML_FEATURE_GENERATION,
  PREDICTION_HORIZON,
  DATA_REFERENCIA,
  TARGET_MODEL
) YES ON LOAD YES ON DATA MOVEMENT WITHOUT MATERIALIZED ZONEMAP
NOCACHE
RESULT_CACHE (MODE DEFAULT)
NOPARALLEL
NOROWDEPENDENCIES
DISABLE ROW MOVEMENT;

-- PK_ML_MODEL_REGISTRY
CREATE UNIQUE INDEX PK_ML_MODEL_REGISTRY ON ML_MODEL_REGISTRY (ID_ML_MODEL_REGISTRY)
TABLESPACE BDQ_001_IUUB PCTFREE 0 INITRANS 2 LOGGING NOPARALLEL NOCOMPRESS;

-- NK_ML_MODEL_REGISTRY (atende tambem a FK para ML_FEATURE_GENERATION)
CREATE UNIQUE INDEX NK_ML_MODEL_REGISTRY
ON ML_MODEL_REGISTRY (ID_ML_FEATURE_GENERATION, PREDICTION_HORIZON, TARGET_MODEL)
TABLESPACE BDQ_001_IUUB PCTFREE 0 INITRANS 2 LOGGING NOPARALLEL COMPRESS ADVANCED HIGH;

-- Constraints
ALTER TABLE ML_MODEL_REGISTRY ADD (
  -- PK_ML_MODEL_REGISTRY
  CONSTRAINT PK_ML_MODEL_REGISTRY PRIMARY KEY (ID_ML_MODEL_REGISTRY)
  USING INDEX PK_ML_MODEL_REGISTRY ENABLE VALIDATE,
  -- FK_ML_MODEL_REGISTRY_ID_ML_FEATURE_GENERATION
  CONSTRAINT FK_ML_MODEL_REGISTRY_ID_ML_FEATURE_GENERATION
  FOREIGN KEY (ID_ML_FEATURE_GENERATION)
  REFERENCES ML_FEATURE_GENERATION (ID_ML_FEATURE_GENERATION) ENABLE VALIDATE,
  -- CK_ML_MODEL_REGISTRY_PREDICTION_HORIZON
  CONSTRAINT CK_ML_MODEL_REGISTRY_PREDICTION_HORIZON CHECK (
    PREDICTION_HORIZON BETWEEN 1 AND 60
  ) ENABLE VALIDATE,
  -- CK_ML_MODEL_REGISTRY_DATA_REFERENCIA
  CONSTRAINT CK_ML_MODEL_REGISTRY_DATA_REFERENCIA CHECK (
    DATA_REFERENCIA = TRUNC(DATA_REFERENCIA, 'MM')
  ) ENABLE VALIDATE,
  -- CK_ML_MODEL_REGISTRY_TARGET_MODEL
  CONSTRAINT CK_ML_MODEL_REGISTRY_TARGET_MODEL CHECK (
    REGEXP_LIKE(TARGET_MODEL, '^[a-zA-Z0-9]+(_[a-zA-Z0-9]+)*$')
  ) ENABLE VALIDATE,
  -- CK_ML_MODEL_REGISTRY_ORCHESTRATOR
  CONSTRAINT CK_ML_MODEL_REGISTRY_ORCHESTRATOR CHECK (
    ORCHESTRATOR IN ('TARGETS', 'HAMILTON')
  ) ENABLE VALIDATE,
  -- CK_ML_MODEL_REGISTRY_RUNTIME_LANGUAGE
  CONSTRAINT CK_ML_MODEL_REGISTRY_RUNTIME_LANGUAGE CHECK (
    RUNTIME_LANGUAGE IN ('JULIA', 'MOJO', 'PYTHON', 'R')
  ) ENABLE VALIDATE
);


-- ======================================================================================
-- ML_MODEL_ARTIFACT
-- ======================================================================================
/*
#' @title Criação da tabela ML_MODEL_ARTIFACT
#'
#' @description
#' Cria a tabela dos artefatos produzidos para cada modelo preditivo, com o conteúdo, o
#' resumo SHA-256 e os metadados da execução.
#'
#' @details
#' O conteúdo fica em uma única coluna, definida por
#' `ML_LIBRARY_ARTIFACT.ARTIFACT_STORAGE`: `CONTENT_TEXT`, `CONTENT_JSON`, `CONTENT_RAW`
#' (conteúdo já comprimido, sem nova compressão) ou `CONTENT_RAW_COMPRESS`.
#' `CONTENT_METADATA` segue o schema
#' `urn:predictive-factory:schemas:artifact-instance-metadata:v1` (linhagem OpenLineage,
#' atestação SLSA, inventário CycloneDX e métricas da execução).
#'
#' Etapas:
#'
#' 1. Cria a tabela particionada por lista automática do tipo de artefato.
#' 1. Cria o índice local e a chave primária por modelo e tipo de artefato; o índice
#'     atende também às FKs.
#' 1. Cria as FKs para `ML_MODEL_REGISTRY` e `ML_LIBRARY_ARTIFACT`, sem exclusão em
#'     cascata.
#' 1. Cria as restrições de resumo SHA-256, de conteúdo em uma única coluna e de JSON.
#'
#' Dependências: `ML_MODEL_REGISTRY` e `ML_LIBRARY_ARTIFACT`.
#'
#' Convenções do projeto:
#'
#' - Dados em `BDQ_001_DUUD` e índices em `BDQ_001_IUUB`; `LOGGING` em tabelas e LOBs.
#' - Chave estrangeira para tabela que não é `ML_*`: `RELY DISABLE NOVALIDATE`.
#' - Anotações `TABLE_ORIGIN`, `TABLE_ROLE` e `TABLE_LIFECYCLE` (Oracle 19.28 ou
#'     superior).
#'
#' @references
#' 1. ORACLE. *Oracle Database SQL Language Reference 19c*: CREATE TABLE.
#'     https://docs.oracle.com/en/database/oracle/oracle-database/19/sqlrf/CREATE-TABLE.html
#' 1. ORACLE. *Oracle Database New Features 19c*: Release Update 19.28.
#'     https://docs.oracle.com/en/database/oracle/oracle-database/19/newft/ru-19-28.html
#' 1. ORACLE. *Oracle Database VLDB and Partitioning Guide 19c*.
#'     https://docs.oracle.com/en/database/oracle/oracle-database/19/vldbg/
#' 1. ORACLE. *Oracle Database SecureFiles and Large Objects Developer's Guide 19c*.
#'     https://docs.oracle.com/en/database/oracle/oracle-database/19/adlob/
#' 1. ORACLE. *Oracle Database JSON Developer's Guide 19c*.
#'     https://docs.oracle.com/en/database/oracle/oracle-database/19/adjsn/
#'
#' @md
#'
#' @author
#' {{< include /docs/authors.qmd >}}
*/

-- Criacao da tabela de artefatos dos modelos
CREATE TABLE ML_MODEL_ARTIFACT (
  ID_ML_MODEL_REGISTRY             NUMBER(8) NOT NULL,
  ID_ML_LIBRARY_ARTIFACT           NUMBER(4) NOT NULL,
  CONTENT_HASH256                  VARCHAR2(64 BYTE) NOT NULL,
  CONTENT_METADATA                 BLOB NOT NULL,
  CONTENT_TEXT                     BLOB,
  CONTENT_JSON                     BLOB,
  CONTENT_RAW                      BLOB,
  CONTENT_RAW_COMPRESS             BLOB
)
SEGMENT CREATION DEFERRED
ORGANIZATION HEAP
TABLESPACE BDQ_001_DUUD
PCTFREE 0
INITRANS 1
STORAGE (
  BUFFER_POOL DEFAULT
  FLASH_CACHE DEFAULT
  CELL_FLASH_CACHE DEFAULT
)
LOGGING
ROW STORE COMPRESS ADVANCED
NO INMEMORY
ANNOTATIONS (
  TABLE_ORIGIN    'PREDICTIVE_FACTORY',
  TABLE_ROLE      'MODEL_OUTPUT',
  TABLE_LIFECYCLE 'ACTIVE'
)
LOB (CONTENT_METADATA) STORE AS SECUREFILE LOB_ML_MODEL_ARTIFACT_CONTENT_METADATA (
  TABLESPACE BDQ_001_DUUD
  DISABLE STORAGE IN ROW
  RETENTION AUTO
  DEDUPLICATE
  COMPRESS HIGH
  DECRYPT
  NOCACHE
  LOGGING
)
LOB (CONTENT_TEXT) STORE AS SECUREFILE LOB_ML_MODEL_ARTIFACT_CONTENT_TEXT (
  TABLESPACE BDQ_001_DUUD
  DISABLE STORAGE IN ROW
  RETENTION AUTO
  DEDUPLICATE
  COMPRESS HIGH
  DECRYPT
  NOCACHE
  LOGGING
)
LOB (CONTENT_JSON) STORE AS SECUREFILE LOB_ML_MODEL_ARTIFACT_CONTENT_JSON (
  TABLESPACE BDQ_001_DUUD
  DISABLE STORAGE IN ROW
  RETENTION AUTO
  DEDUPLICATE
  COMPRESS HIGH
  DECRYPT
  NOCACHE
  LOGGING
)
LOB (CONTENT_RAW) STORE AS SECUREFILE LOB_ML_MODEL_ARTIFACT_CONTENT_RAW (
  TABLESPACE BDQ_001_DUUD
  DISABLE STORAGE IN ROW
  RETENTION AUTO
  DEDUPLICATE
  NOCOMPRESS
  DECRYPT
  NOCACHE
  LOGGING
)
LOB (CONTENT_RAW_COMPRESS) STORE AS SECUREFILE LOB_ML_MODEL_ARTIFACT_CONTENT_RAW_COMPRESS (
  TABLESPACE BDQ_001_DUUD
  DISABLE STORAGE IN ROW
  RETENTION AUTO
  DEDUPLICATE
  COMPRESS HIGH
  DECRYPT
  NOCACHE
  LOGGING
)
READ WRITE
INDEXING ON
PARTITION BY LIST (ID_ML_LIBRARY_ARTIFACT) AUTOMATIC (
  PARTITION P_ML_MODEL_ARTIFACT_LOG_PIPELINE_ENVIRONMENT VALUES (1)
)
NOCACHE
RESULT_CACHE (MODE DEFAULT)
NOPARALLEL
NOROWDEPENDENCIES
DISABLE ROW MOVEMENT;

-- Index Primary Key (local; atende tambem as FKs)
CREATE UNIQUE INDEX PK_ML_MODEL_ARTIFACT
ON ML_MODEL_ARTIFACT (
  ID_ML_MODEL_REGISTRY, ID_ML_LIBRARY_ARTIFACT
)
LOCAL
TABLESPACE BDQ_001_IUUB
PCTFREE 0
INITRANS 2
STORAGE (BUFFER_POOL DEFAULT)
LOGGING
COMPRESS 1
NOPARALLEL;

-- Constraints
ALTER TABLE ML_MODEL_ARTIFACT ADD (
  -- PK_ML_MODEL_ARTIFACT
  CONSTRAINT PK_ML_MODEL_ARTIFACT
    PRIMARY KEY (ID_ML_MODEL_REGISTRY, ID_ML_LIBRARY_ARTIFACT)
    USING INDEX PK_ML_MODEL_ARTIFACT ENABLE VALIDATE,
  -- FK_ML_MODEL_ARTIFACT_ML_MODEL_REGISTRY
  CONSTRAINT FK_ML_MODEL_ARTIFACT_ML_MODEL_REGISTRY
    FOREIGN KEY (ID_ML_MODEL_REGISTRY)
    REFERENCES ML_MODEL_REGISTRY (ID_ML_MODEL_REGISTRY)
    ENABLE VALIDATE,
  -- FK_ML_MODEL_ARTIFACT_ML_LIBRARY_ARTIFACT
  CONSTRAINT FK_ML_MODEL_ARTIFACT_ML_LIBRARY_ARTIFACT
    FOREIGN KEY (ID_ML_LIBRARY_ARTIFACT)
    REFERENCES ML_LIBRARY_ARTIFACT (ID_ML_LIBRARY_ARTIFACT)
    ENABLE VALIDATE,
  -- CK_ML_MODEL_ARTIFACT_CONTENT_HASH256
  CONSTRAINT CK_ML_MODEL_ARTIFACT_CONTENT_HASH256 CHECK (
    REGEXP_LIKE(CONTENT_HASH256, '^[0-9a-f]{64}$', 'c')
  ) ENABLE VALIDATE,
  -- CK_ML_MODEL_ARTIFACT_CONTENT
  CONSTRAINT CK_ML_MODEL_ARTIFACT_CONTENT CHECK (
    NVL2(CONTENT_TEXT, 1, 0) +
    NVL2(CONTENT_JSON, 1, 0) +
    NVL2(CONTENT_RAW,  1, 0) +
    NVL2(CONTENT_RAW_COMPRESS, 1, 0) = 1
  ) ENABLE VALIDATE,
  -- CK_ML_MODEL_ARTIFACT_CONTENT_METADATA
  CONSTRAINT CK_ML_MODEL_ARTIFACT_CONTENT_METADATA CHECK (
    CONTENT_METADATA IS JSON FORMAT JSON STRICT WITH UNIQUE KEYS
  ) ENABLE VALIDATE,
  -- CK_ML_MODEL_ARTIFACT_CONTENT_JSON
  CONSTRAINT CK_ML_MODEL_ARTIFACT_CONTENT_JSON CHECK (
    CONTENT_JSON IS JSON FORMAT JSON STRICT WITH UNIQUE KEYS
  ) ENABLE VALIDATE
);


-- ======================================================================================
-- ML_MODEL_TARGET
-- ======================================================================================
/*
#' @title Criação da tabela ML_MODEL_TARGET
#'
#' @description
#' Cria a amostra rotulada de cada modelo preditivo: um registro por cliente, com a
#' ocorrência (positivo) ou a não ocorrência (negativo) do evento-alvo.
#'
#' @details
#' `DATA_REFERENCIA` é a mesma de `ML_MODEL_REGISTRY`. `EVENT_DATE` é sempre o primeiro
#' dia do mês: para positivos, o mês do evento, entre `DATA_REFERENCIA` menos
#' `PREDICTION_HORIZON` meses mais um e `DATA_REFERENCIA`; para negativos, igual a
#' `DATA_REFERENCIA`. Um cliente aparece uma única vez por modelo.
#'
#' Etapas:
#'
#' 1. Cria a tabela particionada por mês e subparticionada por hash do cliente.
#' 1. Cria o índice local e a chave primária por modelo, data de referência e cliente.
#' 1. Cria as FKs para `ML_MODEL_REGISTRY` e `ML_FEATURE_GENERATION` e a FK `RELY` para
#'     `CLIENTE`.
#' 1. Cria as restrições de data do evento, de divisão da reamostragem, de peso e de
#'     classe.
#'
#' Dependências: `ML_MODEL_REGISTRY` e `ML_FEATURE_GENERATION`; tabela corporativa
#' `CLIENTE`.
#'
#' Convenções do projeto:
#'
#' - Dados em `BDQ_001_DUUD` e índices em `BDQ_001_IUUB`; `LOGGING` em tabelas e LOBs.
#' - Chave estrangeira para tabela que não é `ML_*`: `RELY DISABLE NOVALIDATE`.
#' - Anotações `TABLE_ORIGIN`, `TABLE_ROLE` e `TABLE_LIFECYCLE` (Oracle 19.28 ou
#'     superior).
#'
#' @references
#' 1. ORACLE. *Oracle Database SQL Language Reference 19c*: CREATE TABLE.
#'     https://docs.oracle.com/en/database/oracle/oracle-database/19/sqlrf/CREATE-TABLE.html
#' 1. ORACLE. *Oracle Database New Features 19c*: Release Update 19.28.
#'     https://docs.oracle.com/en/database/oracle/oracle-database/19/newft/ru-19-28.html
#' 1. ORACLE. *Oracle Database VLDB and Partitioning Guide 19c*.
#'     https://docs.oracle.com/en/database/oracle/oracle-database/19/vldbg/
#'
#' @md
#'
#' @author
#' {{< include /docs/authors.qmd >}}
*/

-- Criacao da tabela particionada de alvos
CREATE TABLE ML_MODEL_TARGET (
  ID_ML_MODEL_REGISTRY     NUMBER(8)          NOT NULL,
  ID_ML_FEATURE_GENERATION NUMBER(8)          NOT NULL,
  DATA_REFERENCIA          DATE               NOT NULL,
  SEQUENCIA_CLIENTE        NUMBER(9)          NOT NULL,
  EVENT_DATE               DATE               NOT NULL,
  RESAMPLE_SPLIT           VARCHAR2(16 BYTE)  NOT NULL,
  RESAMPLE_WEIGHT          NUMBER(8,4)        DEFAULT 1.0 NOT NULL,
  TARGET_VALUE             NUMBER(18,6)       DEFAULT 0 NOT NULL,
  TARGET_CLASS             VARCHAR2(30 BYTE)  DEFAULT NULL
)
SEGMENT CREATION DEFERRED
ORGANIZATION HEAP
TABLESPACE BDQ_001_DUUD
PCTFREE 0
INITRANS 1
STORAGE (
  BUFFER_POOL DEFAULT
  FLASH_CACHE DEFAULT
  CELL_FLASH_CACHE DEFAULT
)
LOGGING
ROW STORE COMPRESS ADVANCED
NO INMEMORY
ANNOTATIONS (
  TABLE_ORIGIN    'PREDICTIVE_FACTORY',
  TABLE_ROLE      'ANALYTICS',
  TABLE_LIFECYCLE 'ACTIVE'
)
READ WRITE
INDEXING ON
PARTITION BY RANGE (DATA_REFERENCIA) INTERVAL (NUMTOYMINTERVAL(1, 'MONTH'))
SUBPARTITION BY HASH (SEQUENCIA_CLIENTE) SUBPARTITIONS 16
(PARTITION P_ML_MODEL_TARGET_DATA_REFERENCIA_LEGACY VALUES LESS THAN (DATE '2000-01-01'))
CLUSTERING BY LINEAR ORDER (
  ID_ML_MODEL_REGISTRY,
  SEQUENCIA_CLIENTE
) YES ON LOAD YES ON DATA MOVEMENT WITHOUT MATERIALIZED ZONEMAP
NOCACHE
RESULT_CACHE (MODE DEFAULT)
PARALLEL
NOROWDEPENDENCIES
DISABLE ROW MOVEMENT;

-- PK (local; contem as chaves de particao e de subparticao)
CREATE UNIQUE INDEX PK_ML_MODEL_TARGET
ON ML_MODEL_TARGET (ID_ML_MODEL_REGISTRY, DATA_REFERENCIA, SEQUENCIA_CLIENTE)
LOCAL TABLESPACE BDQ_001_IUUB PCTFREE 0 INITRANS 2 LOGGING NOPARALLEL COMPRESS ADVANCED HIGH;

ALTER TABLE ML_MODEL_TARGET ADD CONSTRAINT PK_ML_MODEL_TARGET
PRIMARY KEY (ID_ML_MODEL_REGISTRY, DATA_REFERENCIA, SEQUENCIA_CLIENTE)
USING INDEX PK_ML_MODEL_TARGET
ENABLE VALIDATE;

-- Foreign Key ID_ML_MODEL_REGISTRY
CREATE INDEX FK_ML_MODEL_TARGET_ID_ML_MODEL_REGISTRY ON ML_MODEL_TARGET (ID_ML_MODEL_REGISTRY)
LOCAL TABLESPACE BDQ_001_IUUB PCTFREE 0 INITRANS 2 LOGGING NOPARALLEL NOCOMPRESS;

ALTER TABLE ML_MODEL_TARGET ADD CONSTRAINT
FK_ML_MODEL_TARGET_ID_ML_MODEL_REGISTRY FOREIGN KEY (ID_ML_MODEL_REGISTRY)
REFERENCES ML_MODEL_REGISTRY (ID_ML_MODEL_REGISTRY)
ENABLE VALIDATE;

-- Foreign Key ID_ML_FEATURE_GENERATION
CREATE INDEX FK_ML_MODEL_TARGET_ID_ML_FEATURE_GENERATION ON ML_MODEL_TARGET (ID_ML_FEATURE_GENERATION)
LOCAL TABLESPACE BDQ_001_IUUB PCTFREE 0 INITRANS 2 LOGGING NOPARALLEL NOCOMPRESS;

ALTER TABLE ML_MODEL_TARGET ADD CONSTRAINT
FK_ML_MODEL_TARGET_ID_ML_FEATURE_GENERATION FOREIGN KEY (ID_ML_FEATURE_GENERATION)
REFERENCES ML_FEATURE_GENERATION (ID_ML_FEATURE_GENERATION)
ENABLE VALIDATE;

-- Foreign Key SEQUENCIA_CLIENTE (tabela corporativa)
ALTER TABLE ML_MODEL_TARGET ADD CONSTRAINT
FK_ML_MODEL_TARGET_SEQUENCIA_CLIENTE FOREIGN KEY (SEQUENCIA_CLIENTE)
REFERENCES CLIENTE (SEQUENCIA_CLIENTE)
RELY DISABLE NOVALIDATE;

ALTER TABLE ML_MODEL_TARGET ADD CONSTRAINT
CK_ML_MODEL_TARGET_EVENT_DATE CHECK (
  EVENT_DATE = TRUNC(EVENT_DATE, 'MM') AND EVENT_DATE <= DATA_REFERENCIA
) ENABLE VALIDATE;

ALTER TABLE ML_MODEL_TARGET ADD CONSTRAINT
CK_ML_MODEL_TARGET_RESAMPLE_SPLIT CHECK (
  RESAMPLE_SPLIT IN ('TRAIN', 'VALID', 'TEST')
) ENABLE VALIDATE;

ALTER TABLE ML_MODEL_TARGET ADD CONSTRAINT
CK_ML_MODEL_TARGET_RESAMPLE_WEIGHT CHECK (
  RESAMPLE_WEIGHT > 0
) ENABLE VALIDATE;

ALTER TABLE ML_MODEL_TARGET ADD CONSTRAINT
CK_ML_MODEL_TARGET_CLASS CHECK (
  REGEXP_LIKE(TARGET_CLASS, '^[a-zA-Z0-9]+(_[a-zA-Z0-9]+)*$')
) ENABLE VALIDATE;


-- ======================================================================================
-- ML_MODEL_PREDICTION
-- ======================================================================================
/*
#' @title Criação da tabela ML_MODEL_PREDICTION
#'
#' @description
#' Cria a tabela dos escores dos modelos preditivos por cliente e data de referência das
#' features de predição.
#'
#' @details
#' `ID_ML_FEATURE_GENERATION` é a geração usada na predição, com a própria data de
#' referência; difere da geração de treino registrada em `ML_MODEL_REGISTRY`.
#'
#' Etapas:
#'
#' 1. Cria a tabela particionada por mês e subparticionada por hash do cliente.
#' 1. Cria o índice local e a chave primária por modelo, data de referência e cliente.
#' 1. Cria as FKs para `ML_MODEL_REGISTRY` e `ML_FEATURE_GENERATION` e a FK `RELY` para
#'     `CLIENTE`.
#' 1. Cria as restrições de data de referência, de classe e de JSON em
#'     `PREDICTION_DETAILS`.
#'
#' Dependências: `ML_MODEL_REGISTRY` e `ML_FEATURE_GENERATION`; tabela corporativa
#' `CLIENTE`.
#'
#' Convenções do projeto:
#'
#' - Dados em `BDQ_001_DUUD` e índices em `BDQ_001_IUUB`; `LOGGING` em tabelas e LOBs.
#' - Chave estrangeira para tabela que não é `ML_*`: `RELY DISABLE NOVALIDATE`.
#' - Anotações `TABLE_ORIGIN`, `TABLE_ROLE` e `TABLE_LIFECYCLE` (Oracle 19.28 ou
#'     superior).
#'
#' @references
#' 1. ORACLE. *Oracle Database SQL Language Reference 19c*: CREATE TABLE.
#'     https://docs.oracle.com/en/database/oracle/oracle-database/19/sqlrf/CREATE-TABLE.html
#' 1. ORACLE. *Oracle Database New Features 19c*: Release Update 19.28.
#'     https://docs.oracle.com/en/database/oracle/oracle-database/19/newft/ru-19-28.html
#' 1. ORACLE. *Oracle Database VLDB and Partitioning Guide 19c*.
#'     https://docs.oracle.com/en/database/oracle/oracle-database/19/vldbg/
#' 1. ORACLE. *Oracle Database JSON Developer's Guide 19c*.
#'     https://docs.oracle.com/en/database/oracle/oracle-database/19/adjsn/
#'
#' @md
#'
#' @author
#' {{< include /docs/authors.qmd >}}
*/

-- Registra as predicoes ou scorings gerados pelo modelo
CREATE TABLE ML_MODEL_PREDICTION (
  ID_ML_MODEL_REGISTRY     NUMBER(8)      NOT NULL,
  ID_ML_FEATURE_GENERATION NUMBER(8)      NOT NULL,
  DATA_REFERENCIA          DATE           NOT NULL,
  SEQUENCIA_CLIENTE        NUMBER(9)      NOT NULL,
  PREDICTION_VALUE         NUMBER(18,6)   NOT NULL,
  PREDICTION_CLASS         VARCHAR2(30 BYTE),
  PREDICTION_DETAILS       VARCHAR2(4000 BYTE)
)
SEGMENT CREATION DEFERRED
ORGANIZATION HEAP
TABLESPACE BDQ_001_DUUD
PCTFREE 0
INITRANS 1
STORAGE (
  BUFFER_POOL DEFAULT
  FLASH_CACHE DEFAULT
  CELL_FLASH_CACHE DEFAULT
)
LOGGING
ROW STORE COMPRESS ADVANCED
NO INMEMORY
ANNOTATIONS (
  TABLE_ORIGIN    'PREDICTIVE_FACTORY',
  TABLE_ROLE      'MODEL_OUTPUT',
  TABLE_LIFECYCLE 'ACTIVE'
)
READ WRITE
INDEXING ON
PARTITION BY RANGE (DATA_REFERENCIA) INTERVAL (NUMTOYMINTERVAL(1, 'MONTH'))
SUBPARTITION BY HASH (SEQUENCIA_CLIENTE) SUBPARTITIONS 16
(PARTITION P_ML_MODEL_PREDICTION_DATA_REFERENCIA_LEGACY VALUES LESS THAN (DATE '2000-01-01'))
CLUSTERING BY LINEAR ORDER (
  ID_ML_MODEL_REGISTRY,
  SEQUENCIA_CLIENTE
) YES ON LOAD YES ON DATA MOVEMENT WITHOUT MATERIALIZED ZONEMAP
NOCACHE
RESULT_CACHE (MODE DEFAULT)
PARALLEL
NOROWDEPENDENCIES
DISABLE ROW MOVEMENT;

-- PK (local; contem as chaves de particao e de subparticao)
CREATE UNIQUE INDEX PK_ML_MODEL_PREDICTION
ON ML_MODEL_PREDICTION (ID_ML_MODEL_REGISTRY, DATA_REFERENCIA, SEQUENCIA_CLIENTE)
LOCAL TABLESPACE BDQ_001_IUUB PCTFREE 0 INITRANS 2 LOGGING NOPARALLEL COMPRESS ADVANCED HIGH;

ALTER TABLE ML_MODEL_PREDICTION ADD CONSTRAINT PK_ML_MODEL_PREDICTION
PRIMARY KEY (ID_ML_MODEL_REGISTRY, DATA_REFERENCIA, SEQUENCIA_CLIENTE)
USING INDEX PK_ML_MODEL_PREDICTION
ENABLE VALIDATE;

-- Foreign Key ID_ML_MODEL_REGISTRY
CREATE INDEX FK_ML_MODEL_PREDICTION_ID_ML_MODEL_REGISTRY ON ML_MODEL_PREDICTION (ID_ML_MODEL_REGISTRY)
LOCAL TABLESPACE BDQ_001_IUUB PCTFREE 0 INITRANS 2 LOGGING NOPARALLEL NOCOMPRESS;

ALTER TABLE ML_MODEL_PREDICTION ADD CONSTRAINT
FK_ML_MODEL_PREDICTION_ID_ML_MODEL_REGISTRY FOREIGN KEY (ID_ML_MODEL_REGISTRY)
REFERENCES ML_MODEL_REGISTRY (ID_ML_MODEL_REGISTRY)
ENABLE VALIDATE;

-- Foreign Key ID_ML_FEATURE_GENERATION
CREATE INDEX FK_ML_MODEL_PREDICTION_ID_ML_FEATURE_GENERATION ON ML_MODEL_PREDICTION (ID_ML_FEATURE_GENERATION)
LOCAL TABLESPACE BDQ_001_IUUB PCTFREE 0 INITRANS 2 LOGGING NOPARALLEL NOCOMPRESS;

ALTER TABLE ML_MODEL_PREDICTION ADD CONSTRAINT
FK_ML_MODEL_PREDICTION_ID_ML_FEATURE_GENERATION FOREIGN KEY (ID_ML_FEATURE_GENERATION)
REFERENCES ML_FEATURE_GENERATION (ID_ML_FEATURE_GENERATION)
ENABLE VALIDATE;

-- Foreign Key SEQUENCIA_CLIENTE (tabela corporativa)
ALTER TABLE ML_MODEL_PREDICTION ADD CONSTRAINT
FK_ML_MODEL_PREDICTION_SEQUENCIA_CLIENTE FOREIGN KEY (SEQUENCIA_CLIENTE)
REFERENCES CLIENTE (SEQUENCIA_CLIENTE)
RELY DISABLE NOVALIDATE;

ALTER TABLE ML_MODEL_PREDICTION ADD CONSTRAINT
CK_ML_MODEL_PREDICTION_DATA_REFERENCIA CHECK (
  DATA_REFERENCIA = TRUNC(DATA_REFERENCIA, 'MM')
) ENABLE VALIDATE;

ALTER TABLE ML_MODEL_PREDICTION ADD CONSTRAINT
CK_ML_MODEL_PREDICTION_CLASS CHECK (
  REGEXP_LIKE(PREDICTION_CLASS, '^[a-zA-Z0-9]+(_[a-zA-Z0-9]+)*$')
) ENABLE VALIDATE;

ALTER TABLE ML_MODEL_PREDICTION ADD CONSTRAINT
CK_ML_MODEL_PREDICTION_DETAILS CHECK (
  PREDICTION_DETAILS IS JSON
) ENABLE VALIDATE;


-- Encerra a gravacao do log
SPOOL OFF;

-- Fim
