#' Calcula a frequencia de colunas discretas
#'
#' @param dbQuery 
#' @param colunasDisc 
#'
#' @returns
#' @export
#'
#' @examples
DbSummaryFrequency <- function(dbQuery, colunasDisc){
  
  frequencyData <- colunasDisc |>
    map(\(columnName){
      dbQuery |>
        count(.data[[columnName]], name = "QTD") |>
        transmute(
          COLUMN_NAME = !!columnName,
          CATEGORY = as.character(.data[[columnName]]),
          QTD
        )
    }) |>
    reduce(union_all) |>
    arrange(COLUMN_NAME, CATEGORY)
  
    return(frequencyData)
}
####
## Fim
#