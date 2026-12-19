#' Converte colunas de texto para fator baseado na contagem de valores unicos
#'
#' @param dadosTibble Tibble contendo os dados carregados do banco
#' @param limiteCategorias Numero maximo de categorias distintas aceitavel
#' 
#' @return Tibble com colunas de baixa cardinalidade convertidas para fator
ConverterTextoParaFator <- function(dadosTibble, limiteCategorias){
  
  # Funcao auxiliar para validar se a coluna atua como variavel categorica
  checarSeEhCategoria <- function(vetorDaColuna) {
    
    seForTexto <- is.character(vetorDaColuna)
    
    decisaoDeConversao <- FALSE
    
    if (seForTexto) {
      
      # Ignora os valores nulos para a realizacao da contagem matematica
      vetorLimpo <- na.omit(vetorDaColuna)
      
      # Conta a cardinalidade de forma otimizada
      quantidadeUnicos <- n_distinct(vetorLimpo)
      
      # Aprova a conversao apenas se nao ultrapassar o teto estipulado
      if(quantidadeUnicos <= limiteCategorias){
        decisaoDeConversao <- TRUE
      }
    }
    
    return(decisaoDeConversao)
  }
  
  # Aplica a mutacao varrendo o tibble com a condicao de aprovacao
  dadosConvertidos <- dadosTibble |> 
    mutate(
      across(where(checarSeEhCategoria), as.factor)
    )
  
  return(dadosConvertidos)
}
####
## Fim
#