#' @title Exibir ou Registrar Mensagem
#'
#' @usage
#' Msg(..., tipo = "print")
#'
#' @description
#' Concatena os argumentos em uma única mensagem, delimitada por quebras de linha, e
#' a exibe no console ou a grava no log de exceções.
#'
#' @details
#' Com `tipo = "print"`, a mensagem é exibida com \code{\link[base]{cat}}; com
#' `tipo = "log"`, é gravada por \code{\link{LogExcecao}}. Outros valores não produzem
#' efeito.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(Msg, code = FALSE),
#'   "Msg_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(Msg, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "Msg_dependencias")`
#'
#' @param ... Partes da mensagem, concatenadas sem separador.
#' @param tipo Caractere: `"print"` (padrão) ou `"log"`.
#'
#' @returns `NULL`, invisível. A função é chamada pelo efeito colateral.
#'
#' @seealso \code{\link{LogExcecao}}, \code{\link{Log}}
#'
#' @references
#' R Core Team. The R Base Package: cat.
#' \url{https://stat.ethz.ch/R-manual/R-devel/library/base/html/cat.html}
#'
#' @examples
#' Msg("Processamento concluido em ", 12, " segundos")
#'
#' @export
Msg <- function(..., tipo = "print"){
  
  argumentos <- list(...)
  
  # Extrai mensage
  mensagem <- paste0("\n", paste0(unlist(argumentos), collapse = ""), "\n", collapse = "") 
  
  # Se gera log da mensagem
  if(tipo == "log"){
    LogExcecao(mensagem)
  } 
  
  # Se exibe mensagem
  if(tipo ==  "print"){
    cat(mensagem)
  }
  
  # Funcao sem retorno
  invisible()
}
####
## Fim
#
