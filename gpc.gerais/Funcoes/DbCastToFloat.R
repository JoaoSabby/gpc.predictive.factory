#' Wrapper para tipagem de float (alta performance In-Memory)
#'
#' @details
#' Explicacao para o tipo = "float" (BINARY_FLOAT)
#' Delega os calculos diretamente ao hardware do servidor
#' Garante desempenho imensamente superior ao tipo NUMBER padrao do Oracle
#' Ideal para variaveis continuas de Machine Learning e operacoes estatisticas
#' Perfeito para z-scores probabilidades e medias onde fracoes exatas nao importam
#' Proibido para dados financeiros faturas saldos chaves primarias e IDs
#' Por operar em base binaria ele nao representa decimais exatos
#'
#' @param expressaoAlvo Nome da coluna ou valor (opcional)
#'
#' @return Metadados em lista (para DbCast) ou instrucao sql (para mutate)
#'
#' @examples
#' \dontrun{
#' # Uso em lote para variaveis continuas de Machine Learning
#' DbCast(
#'   ScorePredito = DbCastToFloat()
#' )
#' 
#' # Uso inline para calculos matematicos acelerados via hardware
#' mutate(
#'   ZScore = !!DbCastToFloat(ZScore)
#' )
#' }
DbCastToFloat <- function(expressaoAlvo = NULL){
  
  # Captura a expressao digitada antes do R tentar avaliar e gerar erro
  capturaAlvo <- substitute(expressaoAlvo)
  
  # Aplica aspas do banco de dados caso o usuario tenha passado o nome da coluna limpo
  if(is.name(capturaAlvo)){
    
    # Ajusta a expressao alvo
    expressaoAlvo <- str_c('"', as.character(capturaAlvo), '"')
  }
  
  # Repassa os parametros devidamente ajustados para o motor central
  resultado <- DbCastSQL(
    tipo = "float", 
    expressaoAlvo = expressaoAlvo
  )
  
  # Retorno da funcao
  return(resultado)
}
####
## Fim
#