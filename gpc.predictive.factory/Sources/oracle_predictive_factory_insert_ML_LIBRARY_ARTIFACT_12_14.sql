/*
#' @title Inclusão dos artefatos 12 a 14 e do contrato 9 em ML_LIBRARY_ARTIFACT (Oracle)
#'
#' @description
#' Script incremental para bases em que `ML_LIBRARY_ARTIFACT` já existe: inclui os
#' tipos `VETIVER_MODEL_CARD` (12), `POINTBLANK_VALID_I` (13) e `POINTBLANK_INFO` (14) e
#' atualiza o contrato de `EVALUATE_MODEL_FEATURE_IMPORTANCE_XGBOOST` (9), que passa a ser
#' produzido por `EvaluateModelFeatureImportanceXGBoost()`.
#'
#' @details
#' Os contratos são os mesmos de `oracle_predictive_factory_create_tables_ML.sql` e dos
#' arquivos JSON desta pasta. Após a execução no Oracle, o catálogo `dk` recebe as mesmas
#' linhas por `duckdb_predictive_factory_insert_ML_LIBRARY_ARTIFACT_12_14.sql`. O script
#' deve ser executado uma única vez; uma segunda execução falha na chave primária, sem
#' alterar os dados.
#'
#' @references
#' 1. ORACLE. *Oracle Database PL/SQL Packages and Types Reference 19c*: DBMS_LOB.
#'     https://docs.oracle.com/en/database/oracle/oracle-database/19/arpls/DBMS_LOB.html
#'
#' @md
#'
#' @author
#' {{< include /docs/authors.qmd >}}
*/

DECLARE
  -- Contrato atualizado do artefato 9, convertido antes do UPDATE
  lContratoImportancia BLOB;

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

  -- EVALUATE_MODEL_FEATURE_IMPORTANCE_XGBOOST: contrato com o novo produtor
  lContratoImportancia := ParaBlobUtf8(q'~{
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
  UPDATE ML_LIBRARY_ARTIFACT
  SET ARTIFACT_CONTRACT = lContratoImportancia
  WHERE ID_ML_LIBRARY_ARTIFACT = 9;

  -- Efetivacao da carga
  COMMIT;
END;
/
