#' Desempenho modelo Regression 
#'
#' @param gabarito 
#' @param predicao 
#'
#' @return
#' @export
#'
#' @examples
DesempenhoRegression <- function(gabarito, predicao){
  
  # Metricas
  Metricas <- metric_set(
    rmse,
    mae,
    mase,
    msd
  )
  
  # Desempenho
  desempenho <- tibble(
    Gabarito = gabarito,
    Predicao = predicao
  ) |> 
    Metricas(
      Gabarito,
      Predicao
    ) |> 
    transmute(
      Metric = .metric,
      Value = .estimate
    ) |> 
    add_row(
      Metric = "medae",
      Value = median(abs(gabarito - predicao))
    ) |> 
    mutate(
      Metric = case_when(
        (Metric == "rmse")  ~ "Root mean squared error",
        (Metric == "mae")   ~ "Mean absolute error",
        (Metric == "medae") ~ "Median absolute error",
        (Metric == "mase")  ~ "Mean absolute scaled error",
        (Metric == "msd")   ~ "Mean signed deviation"
      )
    )

  # Retorno da funcao
  return(desempenho)
}
####
## Fim
#
