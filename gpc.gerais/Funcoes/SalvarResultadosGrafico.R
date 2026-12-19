#' Salvar grafico nos resultados
#'
#' @param grafico 
#' @param arquivo 
#'
#' @return
#' @export
#'
#' @examples
SalvarResultadosGrafico <- function(grafico, arquivo){
  
  # Arquivo grafico
  arquivoGrafico <- str_c(
    "Resultados/[", str_remove_all(Sys.Date(), "-"), "]_",
    arquivo,
    ".jpeg"
  )
  
  # Salvar grafico
  ggsave(
    filename = arquivoGrafico,
    device = "jpeg",
    plot = grafico,
    width = 20,
    height = 10
  )
  
  # Grafico salvo 
  Msg("Salvo em: ", bold(white(arquivoGrafico)))
  
  # Funcao sem retorno
  invisible() 
}
####
## Fim
#