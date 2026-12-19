#' Gravar dados em Csv para SQL
#'
#' @param dados 
#' @param arquivo 
#'
#' @return
#' @export
#'
#' @examples
GravarDadosCsvToSql <- function(dados, arquivo){
  
  #### Valida parametros ####
  if(missing(dados)){
    ErroParametroNaoInformado("dados")
  }
  if(missing(arquivo)){
    ErroParametroNaoInformado("arquivo")
  }
  
  # Se pasta nao existe cria
  dir.create(
    path = dirname(arquivo), 
    recursive = TRUE, 
    mode = "0775", 
    showWarnings = FALSE
  )
  
  #### Processamento ####
  # Etapa processamento
  Msg(yellow("Salvando:", arquivo))
  data.table::fwrite(
    x = dados,
    file = arquivo,
    append = FALSE,
    sep = ";",
    dec = ".",
    row.names = FALSE,
    col.names = TRUE,
    nThread = min(16L, getOption("threads_limit")),
    buffMB = 32L,
    verbose = FALSE,
    na = "",
    showProgress = TRUE
  )
  
  MsgYellow(glue::glue("Arquivo salvo em {arquivo}"))
  
  # Funcao sem retorno
  invisible()
}
####
## Fim
#