#' Transforma colunas em linhas (Unpivot) usando sintaxe nativa Oracle
#'
#' @param query O tbl lazy do dbplyr.
#' @param cols Vetor de strings com as colunas que serao transformadas em linhas.
#' @param names_to Nome da nova coluna que recebera os nomes das variaveis (Padrao: "name").
#' @param values_to Nome da nova coluna que recebera os valores (Padrao: "value").
#' @return Um novo tbl lazy com a estrutura transformada.
#' @examples
#' # Transforma as colunas SaldoCC, SaldoPoupanca em linhas
#' tabela |> DbPivotLonger(c("SaldoCC", "SaldoPoupanca"), names_to = "TipoProduto", values_to = "Valor")
#' @export
DbPivotLonger <- function(query, cols, names_to = "name", values_to = "value"){
  
  # Build and render SQL from a sequence of lazy operations
  queryAtual <- sql_render(query)
  
  # Formata a lista de colunas para o UNPIVOT (col1, col2, col3)
  colsSQL <- str_c(cols, collapse = ", ")
  
  # Monta o SQL nativo do UNPIVOT
  # Utiliza a clausula UNPIVOT do Oracle, que e drasticamente mais rapida que 
  # a abordagem padrao de UNION ALL do dbplyr, pois realiza apenas um scan na tabela.
  # INCLUDE NULLS garante que o comportamento seja igual ao do R (nao sumir com dados)
  querySQL <- glue(
    "SELECT * FROM (
       {queryAtual}
     ) 
     UNPIVOT INCLUDE NULLS (
       {values_to} FOR {names_to} IN ({colsSQL})
     )"
  ) |> 
    sql()
  
  # Nova query
  querySQL <- tbl(
    ConexaoDB(),
    querySQL
  )
  
  # Retorno da funcao
  return(querySQL)
}
####
## Fim
#
