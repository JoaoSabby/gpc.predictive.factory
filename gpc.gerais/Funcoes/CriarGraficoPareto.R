#' Criar grafico pareto com a saida CountPercAcum
#'
#' @param dadosCountPercAcum 
#'
#' @return
#' @export
#'
#' @examples
CriarGraficoPareto <- function(dadosCountPercAcum){
  
  # Coluna referencia
  coluna <- colnames(dadosCountPercAcum)[1]
  
  # Criar grafico
  grafico <- tabela |> 
    rename(
      Categoria := !!sym(coluna)
    ) |> 
    mutate(
      Categoria = Categoria |> 
        fct_reorder(
          .x = desc(Perc)
        )
    ) |> 
    ggplot() +
    geom_bar(
      aes(
        x = Categoria,
        y = Perc,
        fill = Categoria
      ),
      stat = "identity"
    ) +
    geom_line(
      aes(
        x = Categoria,
        y = PercAcum,
        group = ""
      )
    ) +
    geom_point(
      aes(
        x = Categoria,
        y = PercAcum
      )
    ) +
    theme(
      axis.text.x = element_text(
        angle = 90,
        hjust = 1
      ),
      legend.position = "none"
    ) +
    xlab(
      label = coluna
    ) +
    ylab(
      label = "Percentual / Acumulado"
    )
  
  # Retorn da funcao
  return(grafico)
}
####
## Fim
#
