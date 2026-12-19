#' @title Coletar Consulta com Ajuste de Datas
#'
#' @usage
#' collect(x, ...)
#'
#' @description
#' Substitui \code{\link[dplyr]{collect}} no projeto: desagrupa e coleta a consulta e
#' converte as colunas `POSIXct` em `Date`, exceto as colunas de data e hora conhecidas.
#'
#' @details
#' Em consultas DuckDB (`tbl_duckdb_connection`), os tipos são ajustados antes da
#' coleta por \code{\link{DuckdbCollect}}. Após a coleta, as colunas `POSIXct` são
#' convertidas com `as.Date()`, exceto as que contêm `DATA_HORA_INCLUSAO`,
#' `DATA_HORA_EXPIRACAO`, `DATA_HORA_REVOGACAO`, `DATA_HORA_INICIAL_TRANSACAO`,
#' `DATA_HORA_FINAL_TRANSACAO` ou `DATA_HORA_TROCA_SITUACAO`.
#'
#' Por ser definida no ambiente global, a função mascara `dplyr::collect()` nas
#' chamadas sem prefixo de pacote.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(collect, code = FALSE),
#'   "collect_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(collect, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "collect_dependencias")`
#'
#' @param x Consulta `tbl_lazy` (\pkg{dbplyr}) ou data frame.
#' @param ... Ignorado; mantido por compatibilidade com o genérico `collect()`.
#'
#' @returns Tibble com o resultado da consulta.
#'
#' @seealso \code{\link[dplyr]{collect}}, \code{\link{DuckdbCollect}}
#'
#' @references
#' Wickham, H. et al. dplyr: compute, collect e collapse.
#' \url{https://dplyr.tidyverse.org/reference/compute.html}
#'
#' @examples
#' \dontrun{
#' dados <- Db("CLIENTE") |> head(10) |> collect()
#' }
#'
#' @importFrom dplyr across collect contains mutate ungroup where
#' @export
collect <- function(x, ...){
  
  # Preparar os tipos antes da coleta quando a consulta usa DuckDB.
  if("tbl_duckdb_connection" %in% class(x)){
    x <- DuckdbCollect(x)
  }
  
  # Ajusta datas
  resultado <- x |>
    dplyr::ungroup() |>
    dplyr::collect() |>
    dplyr::mutate(
      across(
        where(is.POSIXct) & !contains(
          c(
            'DATA_HORA_INCLUSAO',
            'DATA_HORA_EXPIRACAO', 
            'DATA_HORA_REVOGACAO', 
            'DATA_HORA_INICIAL_TRANSACAO', 
            'DATA_HORA_FINAL_TRANSACAO', 
            'DATA_HORA_TROCA_SITUACAO'
          )
        ),
        as.Date
      )
    )
  
  # Retorna o resultado coletado
  return(resultado)
}
####
## Fim
# 
