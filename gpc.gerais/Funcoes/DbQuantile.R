#' Wrapper para calcular percentis no Oracle In-Memory
#'
#' @param expressaoAlvo Nome da coluna alvo (sem aspas)
#' @param percentil Valor entre 0 e 1 indicando o corte estatistico
#' @param colunaAgrupamento Nome da coluna de quebra para particionamento (opcional)
#'
#' @return Instrucao sql pronta para ser injetada em mutate ou transmute
#'
#' @examples
#' \dontrun{
#' # Uso em mutate calculando a mediana geral da tabela
#' base |>
#'   mutate(
#'     MedianaGlobal = !!DbQuantile(
#'       expressaoAlvo = Valor, 
#'       percentil = 0.5
#'     )
#'   )
#' 
#' # Uso em transmute calculando o P90 particionado por segmento
#' base |>
#'   transmute(
#'     P90Segmento = !!DbQuantile(
#'       expressaoAlvo = Valor, 
#'       percentil = 0.9, 
#'       colunaAgrupamento = Segmento
#'     )
#'   )
#' }
DbQuantile <- function(expressaoAlvo, percentil, colunaAgrupamento = NULL){
  
  # Captura os nomes digitados antes da avaliacao do ambiente
  capturaAlvo <- substitute(expressaoAlvo)
  capturaGrupo <- substitute(colunaAgrupamento)
  
  # Formata a coluna alvo com as aspas duplas exigidas pelo banco
  if(is.name(capturaAlvo)){
    
    alvoSQL <- str_c('"', as.character(capturaAlvo), '"')
    
  } else {
    
    alvoSQL <- as.character(eval(capturaAlvo))
    
  }
  
  # Monta a base da instrucao estatistica nativa do Oracle
  comandoSQL <- str_c(
    "PERCENTILE_CONT(", 
    percentil, 
    ") WITHIN GROUP (ORDER BY ", 
    alvoSQL, 
    ")"
  )
  
  # Verifica se o usuario solicitou o calculo quebrado por grupos
  if(!is.null(capturaGrupo)){
    
    # Formata a coluna de agrupamento com aspas duplas para o banco
    if(is.name(capturaGrupo)){
      
      grupoSQL <- str_c('"', as.character(capturaGrupo), '"')
      
    } else {
      
      grupoSQL <- as.character(eval(capturaGrupo))
      
    }
    
    # Adiciona a clausula de janela analitica particionada no codigo final
    comandoSQL <- str_c(
      comandoSQL, 
      " OVER (PARTITION BY ", 
      grupoSQL, 
      ")"
    )
    
    # Aplica a janela analitica global obrigatoria caso nao haja agrupamento
  } else {
    
    comandoSQL <- str_c(
      comandoSQL, 
      " OVER ()"
    )
  }
  
  resultado <- sql(comandoSQL)
  
  # Retorno da funcao
  return(resultado)
}
####
## Fim
#
