#' @title Exibir o Banner de Inicialização do Motor Preditivo
#'
#' @usage
#' ShowStartupBanner(modelRunConfig)
#'
#' @description
#' `r lifecycle::badge("homologado")`
#'
#' Escreve no console o banner de início da execução do pipeline, com o PID do processo, a
#' data e hora, o identificador do modelo e os parâmetros de contexto da execução.
#'
#' @details
#' A função é chamada por `_targets.R` antes da construção do grafo de dependências. A
#' largura da linha do banner é obtida do terminal com `tput cols`, descontando dois
#' caracteres. O identificador exibido é lido do objeto global `idModel`, publicado por
#' `LoadPredictiveModelRunConfig()`; os demais parâmetros vêm de `modelRunConfig$configs`.
#'
#' ::: {.callout-note}
#' <i class="fa-solid fa-terminal"></i> **Dependência de Terminal:**
#' A chamada `system2("tput", "cols")` requer terminal compatível. Em sessões sem
#' terminal, a largura pode não ser obtida e a construção da linha do banner pode falhar.
#' :::
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(ShowStartupBanner, prefix = "##", code = FALSE,
#'   narrow = TRUE), "ShowStartupBanner_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(ShowStartupBanner, max_depth = 2,
#'   show_imports = "packages", lines = FALSE), "ShowStartupBanner_dependencias")`
#'
#' @section Ciclo de Vida:
#' Função introduzida na versão 0.1.0 do projeto, em estágio homologado.
#'
#' @section Efeitos Colaterais:
#' - escreve no console o banner, os parâmetros do modelo e o aviso de resolução do DAG;
#' - executa o comando de sistema `tput cols`;
#' - imprime, ao final, a lista de estilos de borda de `cli::list_border_styles()`.
#'
#' @param modelRunConfig Lista de configuração do modelo, com a estrutura de
#'   `LoadPredictiveModelRunConfig()`. São usados `configs$targetModel`,
#'   `configs$dataReferencia`, `configs$predictionHorizon`, `configs$summaryWindow` e
#'   `configs$landmarkWindow`.
#'
#' @returns `NULL` invisível. A função é usada apenas pelos efeitos no console.
#'
#' @family Orquestração do Pipeline
#'
#' @seealso \code{\link{LoadPredictiveModelRunConfig}}, \code{\link[cli]{rule}}
#'
#' @references
#' cli: Helpers for Developing Command Line Interfaces.
#' \url{https://cli.r-lib.org/}
#'
#' @examples
#' \dontrun{
#' # Pré-condição: configuração carregada por LoadPredictiveModelRunConfig()
#' modelRunConfig <- LoadPredictiveModelRunConfig()
#' ShowStartupBanner(modelRunConfig)
#' }
#'
#' @importFrom cli cli_alert_info cli_bullets cli_h3 cli_text col_blue col_br_white
#'   col_white list_border_styles rule style_bold
#' @importFrom stringr str_c
#'
#' @export
ShowStartupBanner <- function(modelRunConfig){
  
  ## Exibicao do banner de inicializacao
  # Mensagem de inicio 
  #system("clear")
  cat(
    "\f",
    cli::rule(
      left = stringr::str_c("🚀", "  ", cli::style_bold("IGNIÇÃO DO MOTOR PREDITIVO")),
      right = stringr::str_c("▶️", "  PID ", Sys.getpid(), " | ", stringi::stri_datetime_format(Sys.time(), "dd/MM/yyyy - HH:mm")),
      line = "█",
      col = "white",
      line_col = "orange",
      width = (as.integer(system2("tput", "cols", stdout = TRUE, stderr = TRUE)) - 2L)
    ),
    "\n",
    sep = "" # Remove o espaco em branco invisivel
  )
  
  ## Exibicao do contexto do modelo
  # Alerta de informacao com o icone de "play" azul nativo do cli
  cli::cli_text("")
  cli::cli_text(cli::col_blue(cli::style_bold("Nenhum modelo historico localizado para {idModel} {symbol$play}")))
  cli::cli_text("")
  cli::cli_text(cli::col_white("Acionando a esteira de processamento de dados e treinamento de algoritmos..."))
  cli::cli_text("")
  # Bloco de Parametros em Execucao com o icone de engrenagem
  cli::cli_h3(stringr::str_c("🚩", "  {.strong Contexto do modelo}"))
  cli::cli_bullets(c(
    "*" = "{cli::col_cyan('Alvo da predicao:')} {cli::col_yellow(modelRunConfig$configs$targetModel)}",
    "*" = "{cli::col_cyan('Data de Referencia:')} {cli::col_yellow(modelRunConfig$configs$dataReferencia)}",
    "*" = "{cli::col_cyan('Horizonte Preditivo:')} {cli::col_yellow(modelRunConfig$configs$predictionHorizon)}",
    "*" = "{cli::col_cyan('Janela de Agregacao:')} {cli::col_yellow(modelRunConfig$configs$summaryWindow)}",
    "*" = "{cli::col_cyan('Janela Historica:')} {cli::col_yellow(modelRunConfig$configs$landmarkWindow)}"
  ))
  
  # Linha em branco entre os blocos do console
  cli::cli_text("")
  
  ## Aviso de resolucao do DAG
  # Alerta de aviso com o icone de "ampulheta" nativo do cli
  cli::cli_alert_info(cli::col_br_white("Aguarde a resolução do Grafo Aciclico Direcionado (DAG)"))
  
  # Rodape de encerramento do bloco
  cli::cli_text("")
  cli::list_border_styles()
  
  # Sem retorno
  invisible()
}
####
## Fim
# 
