#' Obter Versao de Pacotes Especificos
#'
#' @param vetorPacotes Vetor character com nomes dos pacotes.
#' @return Um data.frame com pacote e versao.
#' @examples
#' ConsultarVersoes(c("xgboost", "tidymodels", "targets"))
ConsultarVersoesPacotes <- function(vetorPacotes){
  
  # Criando uma tabela de consulta rapida
  tabelaVersoes <- tibble(
    Pacote = vetorPacotes,
    Versao = sapply(vetorPacotes, function(x) as.character(packageVersion(x))),
    Data = sapply(vetorPacotes, function(x) as.character(packageDate(x)))
  ) |> 
    arrange(Pacote)
  
  # Retorna tabela de versio
  return(tabelaVersoes)
}
####
##
# 