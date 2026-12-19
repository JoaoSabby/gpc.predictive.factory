#' @title Indicar Falha em Resultado de try()
#'
#' @usage
#' Erro(param)
#'
#' @description
#' Verifica se um objeto é o resultado de uma avaliação que falhou em
#' \code{\link[base]{try}}, isto é, se possui a classe `try-error`.
#'
#' @details
#' A verificação considera todas as classes do objeto, de modo que equivale a
#' `inherits(param, "try-error")`.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(Erro, code = FALSE),
#'   "Erro_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(Erro, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "Erro_dependencias")`
#'
#' @param param Objeto qualquer, normalmente o valor retornado por `try()`.
#'
#' @returns Lógico de comprimento 1: `TRUE` quando o objeto tem a classe `try-error`.
#'
#' @seealso \code{\link[base]{try}}, \code{\link[base]{inherits}}
#'
#' @references
#' R Core Team. The R Base Package: try.
#' \url{https://stat.ethz.ch/R-manual/R-devel/library/base/html/try.html}
#'
#' @examples
#' Erro(try(log(-1), silent = TRUE))
#' Erro(try(stop("falha"), silent = TRUE))
#'
#' @export
Erro <- function(param){
 any(class(param) == "try-error") 
}
####
## Fim
#
