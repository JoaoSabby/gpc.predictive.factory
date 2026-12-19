#' @title Ordenação e Reestruturação de Arquivos CSV com data.table
#'
#' @usage SortCsvDataTable(csvFilePath, sortColumns)
#'
#' @description Função para carregar um arquivo CSV, reordenar suas colunas conforme a 
#' estrutura da tabela de destino, classificar as linhas com base em chaves específicas 
#' e exportar o resultado para o diretório temporário do sistema.
#'
#' @details A utilização do pacote data.table garante alta performance na leitura 
#' (fread) e gravação (fwrite) de arquivos massivos em memória RAM. A operação de 
#' ordenação (setorderv) é feita por referência, otimizando o consumo de recursos 
#' computacionais. O arquivo de saída preserva o nome original, sendo alocado na 
#' variável de ambiente TMPDIR ou no diretório temporário padrão da sessão R. O 
#' resultado físico deste processo maximiza o Fator de Agrupamento (Clustering Factor) 
#' na inserção dos blocos no Oracle Database.
#'
#' @param csvFilePath Caminho absoluto ou relativo para o arquivo CSV original.
#' @param sortColumns Vetor de caracteres com as colunas para ordenação das linhas.
#'
#' @return Retorna o caminho absoluto do novo arquivo CSV gerado no diretório temporário.
#'
#' @seealso \code{\link[data.table]{fread}}, \code{\link[data.table]{fwrite}}
#'
#' @references 
#' Dowle, M., & Srinivasan, A. (2023). data.table: Extension of data.frame. 
#' URL: https://r-datatable.com
#'
#' @examples
#' # definicao da ordem das colunas identica a estrutura da tabela
#' # colunasTabela <- c(
#' #   "DATA_REFERENCIA", "SEQUENCIA_CLIENTE", "COD_CONTA_BIB", 
#' #   "VALOR_PARCELA", "CONTA_CORRENTE", "COD_AGENCIA", "QUANTIDADE_11"
#' # )
#' 
#' # definicao da ordem de ordenacao das linhas
#' # chavesOrdenacao <- c("DATA_REFERENCIA", "COD_CONTA_BIB", "SEQUENCIA_CLIENTE")
#' 
#' # execucao da funcao
#' # tempCsv <- SortCsvDataTable(
#' #   csvFilePath = "/caminho/original/arquivo.csv", 
#' #   sortColumns = chavesOrdenacao
#' # )
#'
#' @export
SortCsvDataTable <- function(csvFilePath, sortColumns) {
  
  # resolucao do diretorio temporario via variavel de ambiente ou padrao da sessao r
  tmpDir <- tempdir()
  
  # construcao do caminho de saida preservando o nome original do arquivo
  fileName <- basename(csvFilePath)
  tempCsvPath <- file.path(tmpDir, fileName)
  
  # leitura otimizada do arquivo csv original para a memoria ram
  # a formatacao assume o separador de ponto e virgula utilizado no extrator
  dtDados <- data.table::fread(
    file = csvFilePath, 
    sep = ";", 
    header = TRUE, 
    encoding = "UTF-8",
    data.table = TRUE,
    stringsAsFactors = FALSE,
    nThread = parallelly::freeCores()
  )
  
  # reordenacao estrutural das colunas para alinhamento com a tabela de destino
  # a diretiva setcolorder atua por referencia anulando a copia de objetos
  data.table::setcolorder(dtDados, neworder = sortColumns)
  
  # ordenacao fisica das linhas baseada nas chaves de indice fornecidas
  # a diretiva setorderv garante a escrita sequencial padronizada em disco
  data.table::setorderv(dtDados, cols = sortColumns)
  
  # gravacao do arquivo processado no diretorio temporario alvo
  # o parametro quote auto mantem o encapsulamento textual exigido pelo sqlldr
  data.table::fwrite(
    x = dtDados, 
    file = tempCsvPath, 
    sep = ";", 
    dec = ".",
    quote = "auto", 
    row.names = FALSE, 
    na = "",
    col.names = TRUE, 
    verbose = FALSE,
    showProgress = FALSE,
    nThread = min(16L, getOption("threads_limit")),
    buffMB = 32L
  )
  
  return(tempCsvPath)
}
####
## Fim
# 