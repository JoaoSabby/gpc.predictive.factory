#' @title Disponibilizar os Resultados da Execução no Oracle Database
#'
#' @usage
#' DeployOracle(origem = "im", modelRegistry = NULL)
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Copia para o Oracle Database, pelo catálogo `ora` (extensão `oracle`), as linhas das
#' tabelas `ML_*` publicadas no banco em memória (`im`) durante a
#' execução, já com os identificadores definitivos.
#'
#' @details
#' Deploy, no projeto, é tornar os resultados disponíveis aos usuários do Oracle. É
#' chamada por `RunPipeline()` depois de `DeployDuckdb()`, com a mesma origem (`im`). As
#' tabelas são copiadas na ordem das chaves estrangeiras; para cada identificador
#' presente em `im` (geração de features ou modelo), a existência é verificada no Oracle
#' pelo catálogo `ora`, com o identificador escrito como literal
#' (`DuckdbBindParams()`), e a cópia
#' (`INSERT INTO ora.<TABELA> BY NAME SELECT <projeção> FROM im.<TABELA>`) ocorre
#' apenas quando o Oracle ainda não tem linhas daquele identificador. A cópia usa o
#' catálogo `ora`, e não o `ora_bulk`: o catálogo do `oraduck` é somente leitura, e o
#' `COPY ... (FORMAT ORADUCK)` exige destino sem índice e não aceita `BLOB`, o que exclui
#' as tabelas `ML_*`, que têm chave primária e colunas `BLOB`:
#'
#' Nas tabelas com coluna `BLOB` (`ML_FEATURE_GENERATION`, `ML_FEATURE_LINEAGE` e
#' `ML_MODEL_ARTIFACT`), a extensão `oracle` limita cada valor a 65535 bytes, abaixo do
#' tamanho de contratos, lineages e artefatos. Nessas tabelas, as linhas de cada
#' identificador, poucas, são lidas da origem e gravadas pelo `ROracle` (`ConexaoDB()`),
#' linha a linha, com o `BLOB` como lista de `raw` (`ora.type = "blob"`), as colunas `CLOB`
#' do Oracle (como `CONTENT_TEXT`) como texto (`ora.type = "clob"`) e confirmação
#' (`COMMIT`) ao final de cada identificador. Um `BLOB` nulo fica fora do `INSERT`, pois
#' o `ROracle` converte em texto uma lista com elemento nulo.
#'
#' | Tabela | Identificador verificado |
#' |:---|:---|
#' | `ML_FEATURE_GENERATION`, `ML_FEATURE_LINEAGE`, `ML_FEATURE_STORE` | `ID_ML_FEATURE_GENERATION` |
#' | `ML_MODEL_REGISTRY`, `ML_MODEL_TARGET`, `ML_MODEL_ARTIFACT`, `ML_MODEL_PREDICTION` | `ID_ML_MODEL_REGISTRY` |
#'
#' A verificação por identificador, com o filtro levado ao Oracle, evita varrer as
#' tabelas grandes e torna a cópia idempotente: a retomada após uma falha copia apenas
#' o que faltou.
#'
#' Os tipos refinados do DuckDB, que o Oracle não tem, são convertidos na projeção da
#' cópia: `BOOLEAN` vira 0 ou 1, `ENUM` de códigos numéricos vira inteiro e `ENUM` de
#' textos vira `VARCHAR`. Os inteiros sem sinal são convertidos implicitamente.
#'
#' Na execução normal, a origem é `im` e os identificadores são todos os presentes em
#' `im`. Quando um deploy foi interrompido e `im` já não guarda a execução (banco em
#' memória reiniciado ou ocupado por outra execução), `RunPipeline()` completa o deploy
#' a partir do banco nativo (`origem = "dk"`), restrito ao modelo informado em
#' `modelRegistry` e às suas gerações de features (treino e predição), pois `dk` já
#' recebeu todos os resultados em `DeployDuckdb()`.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(DeployOracle, prefix = "##", code = FALSE,
#'   narrow = TRUE), "DeployOracle_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(DeployOracle, max_depth = 2,
#'   show_imports = "packages", lines = FALSE), "DeployOracle_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.2.0 do projeto, em estágio homologado; substitui
#' `Deploy_ORACLE()`.
#'
#' @section Efeitos Colaterais:
#' - insere linhas nas tabelas `ML_*` do Oracle Database, pelo catálogo `ora` ou, nas
#'   tabelas com `BLOB`, pelo `ROracle`;
#' - recria a macro de tabela `VW_ML_FEATURE_LINEAGE`
#'   (`oracle_create_function_VW_ML_FEATURE_LINEAGE.sql.template`), que abre em colunas o
#'   JSON de `ML_FEATURE_LINEAGE` de uma geração, com os filtros como bind variables.
#'
#' @param origem Catálogo de origem das linhas: `"im"` (padrão) ou `"dk"`.
#' @param modelRegistry Inteiro com o identificador definitivo do modelo, que restringe
#'   a cópia a esse modelo e às suas gerações de features. Obrigatório quando
#'   `origem = "dk"`; com o padrão `NULL`, copia todos os identificadores da origem.
#'
#' @returns Vetor de caracteres, invisível, com as tabelas que receberam linhas.
#'
#' @family Fluxo de Dados
#'
#' @seealso \code{\link{AssignIdentifiers_ML_IM}}, \code{\link{DeployDuckdb}},
#'   \code{\link{DropTables_ML_IM}}, \code{\link{RunPipeline}}
#'
#' @references
#' DuckDB Foundation. INSERT Statement: INSERT INTO ... BY NAME.
#' \url{https://duckdb.org/docs/sql/statements/insert}
#'
#' Oracle. Oracle Database Administrator's Guide 19c: Loading Tables (direct-path
#' INSERT).
#' \url{https://docs.oracle.com/en/database/oracle/oracle-database/19/admin/managing-tables.html}
#'
#' @examples
#' \dontrun{
#' DeployOracle()
#' DeployOracle(origem = "dk", modelRegistry = 42L)
#' }
#'
#' @importFrom DBI dbExecute dbGetQuery dbQuoteIdentifier dbCommit
#' @importFrom glue glue
#' @importFrom purrr imap map_lgl walk
#'
#' @export
DeployOracle <- function(origem = "im", modelRegistry = NULL){
  ## Validacao da origem
  # Somente im ou dk; dk exige o modelo
  origem <- match.arg(origem, c("im", "dk"))
  if(origem == "dk" && is.null(modelRegistry)){
    stop("modelRegistry e obrigatorio quando origem = 'dk'.", call. = FALSE)
  }

  ## Identificadores restritos ao modelo
  # Modelo e geracoes de treino e de predicao, quando informado
  idsModelo <- NULL
  idsGeracao <- NULL
  if(!is.null(modelRegistry)){
    idsModelo <- as.integer(modelRegistry)
    idsGeracao <- DBI::dbGetQuery(
      conn = DuckdbConnection(),
      statement = DuckdbBindParams(glue::glue("
        SELECT ID_ML_FEATURE_GENERATION AS ID FROM {origem}.ML_MODEL_REGISTRY WHERE ID_ML_MODEL_REGISTRY = ?
        UNION
        SELECT DISTINCT ID_ML_FEATURE_GENERATION FROM {origem}.ML_MODEL_PREDICTION WHERE ID_ML_MODEL_REGISTRY = ?
      "), list(idsModelo, idsModelo))
    )$ID
  }

  ## Tabelas e identificadores verificados
  # Ordem das chaves estrangeiras
  tabelas <- c(
    ML_FEATURE_GENERATION = "ID_ML_FEATURE_GENERATION",
    ML_FEATURE_LINEAGE = "ID_ML_FEATURE_GENERATION",
    ML_FEATURE_STORE = "ID_ML_FEATURE_GENERATION",
    ML_MODEL_REGISTRY = "ID_ML_MODEL_REGISTRY",
    ML_MODEL_TARGET = "ID_ML_MODEL_REGISTRY",
    ML_MODEL_ARTIFACT = "ID_ML_MODEL_REGISTRY",
    ML_MODEL_PREDICTION = "ID_ML_MODEL_REGISTRY"
  )

  ## Copia de im para o Oracle
  # Por tabela e por identificador, somente o que o Oracle ainda nao tem
  copiadas <- purrr::imap(
    .x = tabelas,
    .f = function(chave, tabela){
      # Identificadores do modelo informado ou todos os presentes na origem
      ids <- if(!is.null(modelRegistry)){
        if(chave == "ID_ML_MODEL_REGISTRY") idsModelo else idsGeracao
      } else {
        DBI::dbGetQuery(
          conn = DuckdbConnection(),
          statement = glue::glue("SELECT DISTINCT {chave} AS ID FROM {origem}.{tabela}")
        )$ID
      }
      # Projecao compativel com o Oracle: o BOOLEAN vira 0 ou 1, o ENUM de codigos
      # numericos vira inteiro e o ENUM de textos vira VARCHAR
      colunas <- DBI::dbGetQuery(
        conn = DuckdbConnection(),
        statement = DuckdbBindParams("
          SELECT column_name, data_type FROM duckdb_columns()
          WHERE database_name = ? AND table_name = ?
          ORDER BY column_index
        ", list(origem, tabela))
      )
      colunasSql <- as.character(DBI::dbQuoteIdentifier(DuckdbConnection(), colunas$column_name))
      projecao <- colunasSql
      logico <- colunas$data_type == "BOOLEAN"
      projecao[logico] <- paste0("CAST(", colunasSql[logico], " AS INTEGER) AS ", colunasSql[logico])
      lista <- startsWith(colunas$data_type, "ENUM")
      codigo <- lista & grepl("^ENUM\\(('[0-9]+'(, )?)+\\)$", colunas$data_type)
      projecao[lista] <- paste0(
        ifelse(codigo[lista], "CAST(CAST(", "CAST("), colunasSql[lista],
        ifelse(codigo[lista], " AS VARCHAR) AS BIGINT)", " AS VARCHAR)"), " AS ", colunasSql[lista]
      )
      # Colunas CLOB da tabela no Oracle, gravadas como CLOB pelo ROracle
      colunasClob <- DBI::dbGetQuery(
        conn = ConexaoDB(),
        statement = paste(
          "SELECT COLUMN_NAME FROM USER_TAB_COLUMNS",
          "WHERE TABLE_NAME = :1 AND DATA_TYPE = 'CLOB'"
        ),
        data = tibble::tibble(tabela = tabela)
      )$COLUMN_NAME
      # Copia cada identificador ausente no Oracle, pelo catalogo ora (o ora_bulk e
      # somente leitura)
      copiado <- purrr::map_lgl(
        .x = ids,
        .f = function(id){
          existeOracle <- DBI::dbGetQuery(
            conn = DuckdbConnection(),
            statement = DuckdbBindParams(glue::glue("SELECT COUNT(*) > 0 AS EXISTE FROM (SELECT 1 FROM ora.{tabela} WHERE {chave} = ? LIMIT 1)"), list(as.integer(id)))
          )$EXISTE
          if(isTRUE(existeOracle)){
            return(FALSE)
          }
          # Tabelas sem BLOB: copia direta pelo catalogo ora
          if(!any(colunas$data_type == "BLOB")){
            DBI::dbExecute(
              conn = DuckdbConnection(),
              statement = DuckdbBindParams(glue::glue("INSERT INTO ora.{tabela} BY NAME SELECT {paste(projecao, collapse = ', ')} FROM {origem}.{tabela} WHERE {chave} = ?"), list(as.integer(id)))
            )
            return(TRUE)
          }
          # Tabelas com BLOB: a extensao oracle limita cada valor a 65535 bytes; as linhas
          # (poucas por identificador) seguem pelo ROracle, que grava BLOB sem esse limite
          dados <- DBI::dbGetQuery(
            conn = DuckdbConnection(),
            statement = DuckdbBindParams(glue::glue("SELECT {paste(projecao, collapse = ', ')} FROM {origem}.{tabela} WHERE {chave} = ?"), list(as.integer(id)))
          )
          # Em erro, desfaz as linhas pendentes do identificador na conexao compartilhada,
          # para que um commit posterior nao as grave pela metade
          tryCatch(
            expr = purrr::walk(
              .x = seq_len(nrow(dados)),
              .f = function(linha){
                registro <- dados[linha, , drop = FALSE]
                # BLOB nulo fica fora do INSERT: o ROracle converte em texto uma lista com
                # elemento nulo; a coluna omitida recebe NULL no Oracle
                presente <- vapply(registro, \(valor) !(is.list(valor) && is.null(valor[[1L]])), logical(1L))
                registro <- registro[, presente, drop = FALSE]
                # BLOB como lista de raw e CLOB como texto, com o tipo do ROracle;
                # integer64 como numerico
                registro[] <- purrr::imap(registro, \(valor, nomeColuna){
                  if(nomeColuna %in% colunasClob){
                    attr(valor, "ora.type") <- "clob"
                    return(valor)
                  }
                  if(is.list(valor)){
                    valor <- unclass(valor)
                    attr(valor, "ora.type") <- "blob"
                    return(valor)
                  }
                  if(inherits(valor, "integer64")) return(as.numeric(valor))
                  valor
                })
                DBI::dbExecute(
                  conn = ConexaoDB(),
                  statement = glue::glue(
                    "INSERT INTO {tabela} ({paste0('\"', names(registro), '\"', collapse = ', ')}) ",
                    "VALUES ({paste0(':', seq_along(registro), collapse = ', ')})"
                  ),
                  data = registro
                )
              }
            ),
            error = \(erro){
              DBI::dbRollback(ConexaoDB())
              stop(erro)
            }
          )
          # Confere, antes de confirmar, se o texto gravado em CLOB devolve os bytes do
          # CONTENT_HASH256; se nao devolver, desfaz as linhas do identificador
          isTextoIntegro <- TRUE
          if(tabela == "ML_MODEL_ARTIFACT"){
            textosLidos <- DBI::dbGetQuery(
              conn = ConexaoDB(),
              statement = paste(
                "SELECT CONTENT_HASH256, CONTENT_TEXT FROM ML_MODEL_ARTIFACT",
                "WHERE ID_ML_MODEL_REGISTRY = :1 AND CONTENT_TEXT IS NOT NULL"
              ),
              data = tibble::tibble(id = as.integer(id))
            )
            hashLidos <- purrr::map_chr(
              .x = textosLidos$CONTENT_TEXT,
              .f = \(texto) digest::digest(
                charToRaw(enc2utf8(texto)),
                algo = "sha256",
                serialize = FALSE
              )
            )
            isTextoIntegro <- all(hashLidos == textosLidos$CONTENT_HASH256)
          }
          if(!isTextoIntegro){
            DBI::dbRollback(ConexaoDB())
            cli::cli_abort("O CONTENT_TEXT do modelo {id} lido do Oracle não confere com o CONTENT_HASH256; nada foi gravado.")
          }
          # Confirma as linhas do identificador (o ROracle nao confirma automaticamente)
          DBI::dbCommit(ConexaoDB())
          TRUE
        }
      )
      any(copiado)
    }
  )

  ## Macro das lineages
  # Recria a macro de tabela VW_ML_FEATURE_LINEAGE, que abre em colunas o JSON das lineages
  DbExecuteTemplate(
    fileTemplate = "oracle_create_function_VW_ML_FEATURE_LINEAGE.sql",
    tagsTemplate = list(tag_function_name = "VW_ML_FEATURE_LINEAGE")
  )

  ## Retorno
  # Tabelas que receberam linhas
  return(invisible(names(tabelas)[unlist(copiadas)]))
}
####
## Fim
#
