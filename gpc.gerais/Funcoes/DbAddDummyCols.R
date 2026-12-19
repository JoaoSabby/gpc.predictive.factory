#' Gerar colunas dummy (One-Hot Encoding) de forma otimizada no banco de dados
#'
#' @param .data O objeto do dbplyr (tbl)
#' @param coluna Nome da coluna categorica fonte (sem aspas)
#' @param valores Vetor com categorias unicas (se NULL busca no banco automaticamente)
#' @param prefixo Prefixo para nomear as colunas (se NULL usa o nome da coluna fonte)
#' @param removerOriginal Flag logica para dropar a coluna fonte ao final do processo
#'
#' @return Objeto dbplyr contendo as novas features binarias
#'
#' @examples
#' \dontrun{
#' # Criacao dinamica buscando as categorias direto no banco
#' base |>
#'   DbAddDummyCols(
#'     coluna = EstadoCivil
#'   )
#' 
#' # Criacao estatica e ultra rapida informando as categorias conhecidas previamente
#' base |>
#'   DbAddDummyCols(
#'     coluna = Segmento,
#'     valores = c(
#'       "Varejo",
#'       "AltaRenda"
#'     ),
#'     prefixo = "Seg_",
#'     removerOriginal = TRUE
#'   )
#' }
DbAddDummyCols <- function(.data, coluna, valores = NULL, prefixo = NULL, removerOriginal = TRUE){
  
  # Captura o nome da expressao para formatacao e o simbolo puro para injecao matematica
  nomeColunaPuro <- as.character(substitute(coluna))
  simboloColuna <- substitute(coluna)
  
  # Verifica se os valores nao foram fornecidos para realizar a busca automatica
  if(is.null(valores)){
    
    # Executa uma query de valores unicos no banco de dados para descobrir as categorias
    valores <- .data |>
      select(
        {{ coluna }}
      ) |>
      filter(
        !is.na({{ coluna }})
      ) |>
      distinct() |>
      pull()
  }
  
  # Remove os valores nulos do vetor de categorias para nao gerar a coluna dummy vazia
  valores <- valores[!is.na(valores)]
  
  # Define o prefixo padrao usando o proprio nome da coluna seguido de underline
  if (is.null(prefixo)){
    
    prefixo <- str_c(nomeColunaPuro, "_")
  }
  
  # Cria uma lista vazia para armazenar as instrucoes e evitar subqueries aninhadas
  expressoesMutate <- list()
  
  # Itera sobre cada categoria mapeada valida para construir a regra binaria correspondente
  for(valorAtual in valores){
    
    # Constroi o nome da nova variavel concatenando o prefixo e o valor da categoria
    nomeVariavelSQL <- str_c(prefixo, valorAtual)
    
    # Monta a expressao R avaliando a igualdade estrita para injecao direta no banco
    expressoesMutate[[nomeVariavelSQL]] <- bquote(
      ifelse(
        .(simboloColuna) == .(valorAtual),
        .(DbCastToLogical("1")),
        .(DbCastToLogical("0"))
      )
    )
    
  }
  
  # Aplica todas as mutacoes de uma vez so garantindo uma unica instrucao plana e super rapida
  queryModificada <- .data |>
    mutate(
      !!!expressoesMutate
    )
  
  # Avalia se a diretriz de exclusao da coluna original esta ativada
  if(removerOriginal){
    
    # Exclui a coluna fonte para manter a base final mais leve
    queryModificada <- queryModificada |>
      select(
        -{{ coluna }}
      )
  }
  
  # Retorno do fluxo com todas as dummies materializadas e sem poluicao visual de SQL
  return(queryModificada)
}
####
## Fim
#
