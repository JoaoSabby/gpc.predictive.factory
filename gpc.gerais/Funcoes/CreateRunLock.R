#' @title Criar o Arquivo de Bloqueio da Execução
#'
#' @usage
#' CreateRunLock(runPath)
#'
#' @description
#' Cria o arquivo `_RUNNING.lock` na pasta da execução, indicando que o pipeline está
#' em andamento.
#'
#' @details
#' O arquivo registra, em linhas `chave=valor`, o status (`running`), a data e hora de
#' início e o usuário do sistema (`USER`). Um arquivo existente é sobrescrito. O
#' conteúdo também é exibido no console.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(CreateRunLock, code = FALSE),
#'   "CreateRunLock_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(CreateRunLock, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "CreateRunLock_dependencias")`
#'
#' @param runPath Caractere com o caminho da pasta da execução.
#'
#' @returns Caractere, invisível, com o conteúdo gravado.
#'
#' @seealso \code{\link[base]{writeLines}}
#'
#' @references
#' Nenhuma referência verificável identificada.
#'
#' @examples
#' \dontrun{
#' CreateRunLock("/caminho/da/execucao")
#' }
#'
#' @importFrom cli cli_alert_success
#' @importFrom stringr str_c
#' @export
CreateRunLock <- function(runPath){
  
  # Define o caminho completo do arquivo de lock
  lockPath <- file.path(runPath, "_RUNNING.lock")
  
  mensagem <- str_c(
    "status=running\n",
    str_c("iniciou=", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n"),
    str_c("usuario=", Sys.getenv("USER"), "\n")
  )
  
  # Escreve o conteudo do arquivo com informacoes de execucao
  writeLines(
    # Vetor de texto com status, horario de inicio e usuario
    text = mensagem,
    # Caminho onde o arquivo sera criado
    con = lockPath
  )
  
  # Exibe o conteudo gravado no console
  cli_alert_success(mensagem)
  
  # Retorna sucesso invisivel
  return(invisible(mensagem))
}
####
## Fim
#
