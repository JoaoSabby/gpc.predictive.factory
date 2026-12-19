#' Padronizar a definição do tipo físico de dados no Oracle
#' 
#' @param tipo "integer", "double", "float", "character" ou "date".
#' @param tamanho Quantidade de dígitos ou caracteres (Obrigatório para integer, double e character).
#' @param decimais Quantidade de casas decimais (Apenas para double).
#' @return Lista padronizada lida pela função DbCast.
#' @examples
#' # Exemplo para IDs ou numéricos inteiros de até 8 dígitos
#' DbDataType("integer", 8)
#' 
#' # Exemplo para valores monetários com 15 dígitos totais e 2 casas decimais
#' DbDataType("double", 15, 2)
#' 
#' # Exemplo para variáveis contínuas de alta performance (Machine Learning)
#' DbDataType("float")
#' 
#' # Exemplo para textos ou fatores de até 20 caracteres
#' DbDataType("character", 20)
#' 
#' # Exemplo para campos de data (ideal para conversão de timestamps)
#' DbDataType("date")
DbDataType <- function(tipo = c("integer", "double", "float", "character", "date", "logical"), tamanho = NULL, decimais = NULL){
  
  # Valida e extrai o argumento 'tipo' fornecido em relação às opções permitidas.
  tipo <- match.arg(tipo)
  
  # Cria uma lista contendo as propriedades do tipo de dado e armazena no objeto 'resultado'.
  resultado <- list(
    tipo = str_to_lower(tipo), 
    tamanho = tamanho, 
    decimais = decimais
  )
  
  # Retorno da função
  return(resultado)
}
####
## Fim
#