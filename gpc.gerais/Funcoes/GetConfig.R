#' @title Obter Configuração Global
#'
#' @usage
#' GetConfig(configName, default = NULL)
#'
#' @description
#' Retorna o valor de uma opção definida com o pacote \pkg{options} no ambiente global
#' ou o valor `default` quando a opção não existe.
#'
#' @details
#' A consulta usa \code{\link[options]{opt}} com `env = .GlobalEnv`, que considera, em
#' ordem, a opção do R, a variável de ambiente associada e o valor padrão declarado.
#' Qualquer erro na consulta resulta no retorno de `default`; avisos são suprimidos.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(GetConfig, code = FALSE),
#'   "GetConfig_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(GetConfig, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "GetConfig_dependencias")`
#'
#' @param configName Caractere com o nome da opção.
#' @param default Valor retornado quando a opção não está definida. Padrão `NULL`.
#'
#' @returns Valor da opção ou `default`.
#'
#' @seealso \code{\link[options]{opt}}, \code{\link[options]{define_option}}
#'
#' @references
#' Kelkhoff, D. options: Simple, Consistent Package Options.
#' \url{https://dgkf.github.io/options/}
#'
#' @examples
#' \dontrun{
#' GetConfig("predy_tune_debug", default = FALSE)
#' }
#'
#' @importFrom options opt
#' @export
GetConfig <- function(configName, default = NULL){
  
  # Resultado
  configuracao <- tryCatch(
    expr = suppressWarnings(
      options::opt(
        x = configName,
        default = default,
        env = .GlobalEnv
      )
    ),
    error = function(e){
      default
    }
  )
  
  # Retorna a configuracao ou o default
  return(configuracao)
}
####
## Fim
# 
