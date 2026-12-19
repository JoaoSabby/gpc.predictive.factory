#' @title Registrar Mensagem no Log Diário
#'
#' @usage
#' Log(...)
#'
#' @description
#' Concatena os argumentos e grava a mensagem, seguida da data e hora, como nova linha
#' do arquivo `Log_AAAAMMDD.log` na pasta indicada pela variável de ambiente `DirLog`.
#'
#' @details
#' A gravação usa \code{\link[data.table]{fwrite}} com `append = TRUE`, de modo que
#' cada chamada acrescenta uma linha ao arquivo do dia. O carimbo de tempo tem o
#' formato `%Y-%m-%d %H:%M:%S:` e é anexado ao fim da mensagem.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(Log, code = FALSE),
#'   "Log_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(Log, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "Log_dependencias")`
#'
#' @param ... Partes da mensagem, concatenadas sem separador.
#'
#' @returns `NULL`, invisível. A função é chamada pelo efeito colateral.
#'
#' @seealso \code{\link{LogExcecao}}, \code{\link{Msg}}
#'
#' @references
#' Barrett, T. et al. data.table: Extension of data.frame. fwrite.
#' \url{https://rdatatable.gitlab.io/data.table/reference/fwrite.html}
#'
#' @examples
#' \dontrun{
#' Log("Tabela consultada: ", "CLIENTE")
#' }
#'
#' @importFrom data.table fwrite
#' @importFrom stringr str_c str_remove_all
#' @importFrom tibble as_tibble
#' @export
Log <- function(...){
  
  argumentos <- list(...)
  
  # Monta mensagem
  mensagem <- str_c(str_c(unlist(argumentos), collapse = ""), format(Sys.time(), "%Y-%m-%d %H:%M:%S:"))

  # Grava log
  data.table::fwrite(
    x = as_tibble(mensagem),
    file = file.path(Sys.getenv("DirLog"), str_c("/Log_", str_remove_all(Sys.Date(), "-"), ".log")),
    append = TRUE,
    col.names = FALSE
  )
  
  # Funcao sem retorno
  invisible()
}
####
## Fim
#
