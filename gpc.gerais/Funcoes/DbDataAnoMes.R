#' Wrapper otimizado para conversao de DATE ou timestamp em Ano/Mes - YYYY-MM)
#' @details
#' O collect retorna data YYYY-MM-01
#' 
#' @param colunaData Nome da coluna original do tipo DATE
#'
#' @return Instrucao SQL nativa para o dbplyr 
#'
#' @examples
#' \dontrun{
#' query |>
#'   mutate(
#'     Safra = !!DbDataAnoMes(DataRegistro)
#'   ) |>
#'   group_by(Cli, Safra)
#' }
DbDataAnoMes <- function(colunaData){
  
  # Captura o nome da coluna digitada pelo usuario
  nomeColuna <- as.character(substitute(colunaData))
  
  # Constroi a instrucao SQL nativa de alta performance do Oracle usando str_c
  instrucaoSQL <- str_c("TRUNC(\"", nomeColuna, "\", 'MM')")
  
  # Converte a string em uma expressao SQL pura que o dbplyr entende e nao tenta traduzir
  resultado <- sql(instrucaoSQL)
 
  # Retorn oda funcao 
  return(resultado)
}
####
## Fim
#
