#' @title Interromper a Execução por Parâmetro Não Informado
#'
#' @usage
#' ErroParametroNaoInformado(parametro)
#'
#' @description
#' Interrompe a execução com a mensagem padronizada
#' `"Parametro <parametro> nao informado!"`.
#'
#' @details
#' É chamada pelas funções do projeto na validação de argumentos obrigatórios, após
#' `missing()`. Quando o próprio argumento `parametro` não é informado, a função
#' chama a si mesma para reportar a omissão.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(ErroParametroNaoInformado, code = FALSE),
#'   "ErroParametroNaoInformado_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(ErroParametroNaoInformado, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "ErroParametroNaoInformado_dependencias")`
#'
#' @param parametro Caractere com o nome do parâmetro ausente.
#'
#' @returns Não retorna: sempre gera erro com \code{\link[base]{stop}}.
#'
#' @seealso \code{\link[base]{missing}}, \code{\link[base]{stop}}
#'
#' @references
#' R Core Team. The R Base Package: stop.
#' \url{https://stat.ethz.ch/R-manual/R-devel/library/base/html/stop.html}
#'
#' @examples
#' \dontrun{
#' ErroParametroNaoInformado("dataReferencia")
#' }
#'
#' @export
ErroParametroNaoInformado <- function(parametro){

  #### Validacao dos parametros ####
  if(missing(parametro)){
    ErroParametroNaoInformado("parametro")
  }
  
  #### Processamento ####
  stop(paste0("Parametro ", parametro, " nao informado!"))
}
####
## Fim
#
