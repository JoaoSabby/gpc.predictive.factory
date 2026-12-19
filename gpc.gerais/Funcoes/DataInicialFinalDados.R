#' Monta data inicial e final para busca de dados
#'
#' @param qtdMeses Tamanho do periodo a ser retornado
#' @param dataFinal Opcional: mes final a ser retornado (ira retornar a ultima data do mes). Caso nao informado, ira consultar a maior data da tabela HISTORICO_CLIENTE
#'
#' @return
#' @export
#'
#' @examples
DataInicialFinalDados <- function(dataFinal = DbDataMax("vdz"), qtdMeses){
  
  if(missing("qtdMeses")){
    ErroParametroNaoInformado("qtdMeses")
  }
  
  # Objeto para datas 
  datas <- list()
  
  # Data final de apuracao dos dados
  datas$dataFinal <- dataFinal |> 
    ymd() |> 
    floor_date()
  
  # Data inicial
  datas$dataInicial <- (datas$dataFinal - months(qtdMeses - 1L))
  
  # Forca para dia primeiro
  day(datas$dataInicial) <- 1L
  
  # Forca para ultimo dia do mes
  day(datas$dataFinal) <- days_in_month(datas$dataFinal)
  
  # Data inicial
  datas$dataInicial %<>% 
    ymd()
  
  # Data final
  datas$dataFinal %<>% 
    ymd()
  
  # Retorno da funcao
  return(datas)
}
####
## Fim
#
