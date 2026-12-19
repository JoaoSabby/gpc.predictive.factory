#' Carrega dados e substitui caracteres invalidos por espaco
#'
#' @param arquivoCsv 
#'
#' @return
#' @export
#'
#' @examples
CarregarDadosCsvHex <- function(arquivoCsv){
  
  #### Valida parametros ####
  if(missing("arquivoCsv")){
    ErroParametroNaoInformado("arquivoCsv")
  }
  
  #### Processamento ####

  # Carrega arquivoCsv como raw
  dados <- read_file_raw(
    file = arquivoCsv
  )
  
  # Espacos em hexadecimal
  hexEspaco <- charToRaw(" ")
  
  # Caracter invalido
  lowValues <- as.raw(00)
  
  # Elimina caracteres invalidos
  dados <- if_else(
    condition = (dados == lowValues),
    true = hexEspaco,
    false = dados
  )

  # Retorna texto
  dados <- rawToChar(dados)

  # Ajusta encoding
  dados <- iconv(
    x = dados, 
    from = "latin1", 
    to = "UTF-8"
  )
  
  # Novo arquivoCsv corrigido
  arquivoCsvCorrigido <- str_c(
    "Dados/CsvCorrigidos/Corrigido_",
    str_sub(
      string = arquivoCsv,
      start = 13
    )
  )

  # Grava arquivoCsv corrigido
  write_file(
    x = dados,
    path = arquivoCsvCorrigido,
    append = FALSE
  )
  
  # Importa arquivoCsv
  dados <- CarregarDadosCsvNormal(
    arquivoCsv = arquivoCsvCorrigido
  )
  
  # Retorno da funcao
  return(dados)
}
####
## Fim
#