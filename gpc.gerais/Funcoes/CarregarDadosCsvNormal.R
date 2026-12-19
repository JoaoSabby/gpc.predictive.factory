#' Carregar dados de arquivoCsv texto
#'
#' @param arquivoCsv 
#' @param colClassChar 
#'
#' @return
#' @export
#'
#' @examples
CarregarDadosCsvNormal <- function(arquivoCsv, colClassChar = TRUE, header = FALSE){
  
  #### Valida parametros ####
  if(missing("arquivoCsv")){
    ErroParametroNaoInformado("arquivoCsv")
  }
  
  # Mensagem de processamento
  cat(str_c("\n", "Carregando arquivo: " , cyan(arquivoCsv), "\n"))
  #cat("\n" %+% "Carregando arquivo: " %+% cyan(arquivoCsv)  %+% "\n") # nao printa depois da atualizacao do R
  
  # Inicializa classes
  classes <- NULL
  
  # Se todas as classes devem ser character
  if(colClassChar){
    
    # Buscar dados para apurar numero de colunas
    dados <- data.table::fread(
      file = arquivoCsv,
      sep = ";",
      dec = ",",
      data.table = FALSE,
      header = FALSE,
      encoding = "UTF-8",
      nrows = 1L,
      verbose = FALSE,
      stringsAsFactors = FALSE,
      blank.lines.skip = TRUE,
      nThread = getOption("threads_limit"),
    )  
    
    # Classes
    classes <- rep("character", times = ncol(dados))
  } else {
    classes = NULL
  }

  # Buscar dados do arquivoCsv csv
  dados <- data.table::fread(
    file = arquivoCsv,
    sep = ";",
    dec = ",",
    data.table = FALSE,
    header = header,
    encoding = "UTF-8",
    stringsAsFactors = FALSE,
    blank.lines.skip = TRUE,
    strip.white = TRUE,
    showProgress = TRUE,
    colClasses = classes,
    nThread = getOption("threads_limit"),
    verbose = FALSE,
    na.strings = ""
  ) |> 
    as_tibble()

  # Retorno da funcao
  return(dados)
}
####
## Fim
#