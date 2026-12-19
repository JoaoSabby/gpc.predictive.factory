#' Adiciona uma coluna contendo a recencia (em linhas) desde a última vez que a 'condicaoReset' foi verdadeira.
#'
#' @param query Query sql Oracle (dbplyr)
#' @param colDestino Nome da nova coluna 
#' @param condicaoReset Condicao para reiniciar contagem 
#' @param colOrdem Coluna que define a ordem das linhas
#'
#' @returns Nova coluna'colDestino' contendo a recencia (em linhas) desde a última vez que a 'condicaoReset' foi verdadeira
#' @export
#'
#' @examples
DbAddColRecencia <- function(query, condicaoReset, colDestino, colGroup, colOrdem) {
  
  # Conta linhas desde a última vez que 'condicaoReset' foi VERDADEIRA
  query <- query |> 
    # Cria o marco zero, somando 1 toda vez que a condicao for verdadeira
    group_by({{ colGroup }}) |>
    window_order({{ colOrdem }}) |>
    mutate(
      .grupo_reset = cumsum(
        x = ifelse(
          test = {{ condicaoReset }}, 
          yes = 1L, 
          no = 0L
        )
      )
    ) |>
    ungroup() |> 
    # Calcula a recência dentro da ilha criada, se for reset, soma 0. Se não for, vai somando 1 a cada linha
    group_by({{ colGroup }}, .grupo_reset) |>
    window_order({{ colOrdem }}) |>
    mutate(
      {{ colDestino }} := cumsum(
        x = ifelse(
          test = {{ condicaoReset }}, 
          yes = 0L, 
          no = 1L
        )
      )
    ) |>
    # Limpeza das variaveis auxiliares e do agrupamento
    ungroup() |>
    mutate(
      {{ colDestino }} := sql(glue("CAST(\"{as_label(enquo(colDestino))}\" AS NUMBER(2))"))
    ) |> 
    select(-.grupo_reset)
  
  # Retorno da funcao
  return(query)
}
####
## Fim
#
