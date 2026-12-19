#' @title Renderizador de Arquivo de Controle SQL*Loader
#' 
#' @usage TemplateRenderControlFileLoader(csvFiles)
#' 
#' @description Inspeciona a estrutura inicial de arquivos CSV, alinha verticalmente
#' as colunas e tipos temporais, resolve o caminho do modelo de controle no ambiente
#' e executa a renderização do script .ctl para o Oracle Database.
#' 
#' @details A função localiza o arquivo modelo \code{oracle_sqlplus_control_file_loader.ctr.template}
#' no diretório apontado pela variável de ambiente \code{R_DIR_TEMPLATE}. A primeira linha
#' de dados de \code{csvFiles[1]} é avaliada para inferência do formato temporal
#' \eqn{\text{YYYY-MM-DD}}. O comprimento máximo entre os nomes das colunas:
#' \deqn{L = \max_{1 \le j \le p} \mathrm{nchar}(c_j)}
#' é utilizado para calcular o espaçamento horizontal necessário para que todas as
#' cláusulas \code{DATE "YYYY-MM-DD"} fiquem alinhadas na mesma posição de coluna.
#' 
#' @section Flow Chart: 
#' `r flow::flow_embed(flow::flow_view(TemplateRenderControlFileLoader), "TemplateRenderControlFileLoader")`
#' 
#' @param csvFiles Vetor de caracteres (\code{character}) contendo os caminhos para
#' @param tableName 
#' um ou mais arquivos CSV a serem importados.
#' @return Vetor de caracteres (\code{character}) contendo o arquivo de controle pronto.
#' 
#' @seealso \code{\link[data.table]{fread}}, \code{\link{TemplateRender}}
#' 
#' @references Oracle Corporation. (2021). \emph{Oracle Database Utilities: SQL*Loader}.
#' Disponível em: \url{https://docs.oracle.com/en/database/oracle/oracle-database/}
#' 
#' @examples
#' \dontrun{
#' arquivos <- c("/dados/carga_01.csv", "/dados/carga_02.csv")
#' ctl <- TemplateRenderControlFileLoader(
#'   csvFiles = arquivos
#' )
#' }
#' @export
TemplateRenderControlFileLoader <- function(tableName, csvFiles){
  
  # Validacao de consistencia do argumento tableName
  if(!is.character(tableName) || length(tableName) != 1 || tableName == ""){ 
    stop("O parametro tableName deve ser uma cadeia de caracteres nao vazia.")
  }
  
  # Validacao da existencia e conteudo do vetor de arquivos CSV
  if(!is.character(csvFiles) || length(csvFiles) == 0){ 
    stop("O parametro csvFiles deve conter ao menos um caminho valido.")
  }
  
  # Carrega colunas do CSV
  columnCsv <- data.table::fread(
    sep2 = ";",
    file = csvFiles[1L],
    header = TRUE,
    nrows = 1L,
    verbose = FALSE,
    encoding = "UTF-8",
    data.table = FALSE
  ) |> 
    colnames()
  
  #  Busca estrutura da tabela
  estrutura <- dbGetQuery(
    conn = ConexaoDB(),
    statement = glue::glue_sql("
    SELECT
      COLUMN_NAME, DATA_TYPE
    FROM 
      USER_TAB_COLS
    WHERE 
      TABLE_NAME = {tableName}
        AND USER_GENERATED  = 'YES' 
        AND VIRTUAL_COLUMN  = 'NO'
        AND IDENTITY_COLUMN = 'NO'
    ORDER BY
      COLUMN_ID
    ", .con = ConexaoDB())
  ) |> 
    as_tibble() |> 
    filter(
      !COLUMN_NAME %in% c(
        "ORA_ARCHIVE_STATE",
        "DQ_AUDIT_ID"
      )
    ) |> 
    mutate(
      COLUMN_NAME = factor(
        x = COLUMN_NAME,
        levels = columnCsv
      )
    ) |> 
    arrange(COLUMN_NAME)
  
  # Calculo do maior comprimento entre os identificadores para alinhamento
  maxColumnLength <- max(nchar(levels(estrutura$COLUMN_NAME)))
  
  # Alocacao do vetor de strings para os campos estruturados da tabela
  columnDefinitions <- character(0L)
  
  # Inspecao campo a campo com alinhamento vertical dos tipos de dados
  columnDefinitions <- sapply(
    X = seq_row(estrutura),
    FUN = function(linha){
      
      # Coluna da tabela
      currentName <- as.character(estrutura$COLUMN_NAME[linha])
      
      # Pasdding de identacao
      paddingSpaces <- paste(rep(" ", (34L - nchar(currentName))), collapse = "")
      
      # Testa os tipos de colunas
      if(estrutura$DATA_TYPE[linha] == "DATE"){ 
        paste0(currentName, paddingSpaces, "DATE \"YYYY-MM-DD\"")
      } else if(estrutura$DATA_TYPE[linha] == "TIMESTAMP(6)"){
        paste0(currentName, paddingSpaces, "TO_TIMESTAMP(:", currentName, ",'YYYY-MM-DD HH24:MI:SS\".\"FF3')")
      } else { 
        currentName
      }
    },
    USE.NAMES = FALSE,
    simplify = TRUE
  )
  
  # Formatacao das instrucoes INFILE para cada arquivo informado
  csvFilesBlock <- paste0("INFILE '", csvFiles, "'", collapse = "\n")
  
  # Consolidacao das colunas separadas por virgula com identacao fixa
  csvColumnsBlock <- paste(columnDefinitions, collapse = ",\n  ")
  
  # Se possui data de referencia
  if("DATA_REFERENCIA" %in% estrutura$COLUMN_NAME){
    operation <- "APPEND"
  } else {
    operation <- "TRUNCATE"
  }
  
  # Diretorio base
  base_dir <- "/soft/bdq/data/ufrgs/gpc.etl.oracle/Dados/full_reload"
  
  # Mapeamento dos pares de substituicao de tags do modelo
  tagsTemplate <- c(
    tag_table_name  = tableName,
    tag_operation   = operation,
    tag_base_dir    = base_dir,
    tag_csv_files   = csvFilesBlock,
    tag_csv_columns = csvColumnsBlock
  )

  # Renderizacao do arquivo delegada para a funcao TemplateRender
  renderedControlFile <- TemplateRender(
    fileTemplate = "oracle_control_file_loader.ctr",
    tagsTemplate = tagsTemplate
  )
  
  # Retorno do script de controle gerado com todas as tags substituidas
  return(renderedControlFile)
}
####
## Fim
#