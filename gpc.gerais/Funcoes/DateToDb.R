#' Ajusta data para persistir no banco de dados
#'
#' @param data Data para persistir no banco de dados
#'
#' @return
#' @export
#'
#' @examples
DateToDb <- function(data){
  
  # Ajusta data para persistir no banco de dados
  ymd_hms(
    str_c(data, " 00:00:00"),
    tz = "America/Sao_Paulo",
    locale = "pt_BR.UTF-8"
  )
}
####
## Fim
#