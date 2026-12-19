#' @title Recuperar Arquivos de um Backup
#'
#' @usage
#' Recovery(dataBackup, arquivo = NULL)
#'
#' @description
#' Descompacta o backup mais recente com data igual ou anterior a `dataBackup` na pasta
#' `<parSys$DirProjetos>/Recovery/AAAAMMDD` e exibe um resumo no console.
#'
#' @details
#' Os backups são procurados em `parSys$DirBackupProjetos`, com nomes
#' `Backup_AAAAMMDD.zip` ou `Backup_AAAA-MM-DD.zip`. A pasta de recuperação é criada
#' com permissão `775`. A descompactação é feita por \code{\link{Unzip}} e o resumo
#' (data, dia da semana e informações retornadas pela descompactação) é exibido em
#' uma caixa formatada com \code{\link[cli]{boxx}}.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(Recovery, code = FALSE),
#'   "Recovery_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(Recovery, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "Recovery_dependencias")`
#'
#' @param dataBackup Data alvo do backup (`Date` ou texto `"AAAA-MM-DD"` ou
#'   `"AAAAMMDD"`).
#' @param arquivo Reservado para a recuperação de um único arquivo; o valor não é
#'   utilizado pela implementação atual, que extrai todo o conteúdo.
#'
#' @returns `NULL`, invisível. A função é chamada pelo efeito colateral.
#'
#' @seealso \code{\link{Backup}}, \code{\link{Unzip}}
#'
#' @references
#' Nenhuma referência verificável identificada.
#'
#' @examples
#' \dontrun{
#' Recovery("2026-11-30")
#' }
#'
#' @importFrom cli boxx col_br_cyan col_cyan col_white style_bold
#' @importFrom dplyr arrange desc filter mutate select slice_head
#' @importFrom glue glue
#' @importFrom lubridate wday ymd
#' @importFrom stringr str_c str_extract str_remove_all
#' @importFrom tibble tibble
#' @export
Recovery <- function(dataBackup, arquivo = NULL){
  
  #### Valida parametros ####
  if(missing("dataBackup")){
    ErroParametroNaoInformado("dataBackup")
  }
  
  # Data editada
  editDate <- str_remove_all(dataBackup, "-")
  
  # Data do backup alvo
  dataBackup <- ymd(editDate)
  
  # Arquivo de Backup
  arquivoBackup <- glue::glue("{parSys$DirBackupProjetos}Backup_{editDate}.zip")
  
  # Faz backup 
  arquivoBackup <- tibble(
    full_path = list.files(
      path = dirname(arquivoBackup),
      pattern = "^Backup_([0-9]{4}-[0-9]{2}-[0-9]{2}|[0-9]{8}).zip$",
      all.files = TRUE,
      recursive = FALSE,
      full.names = TRUE,
      ignore.case = TRUE,
      include.dirs = TRUE
    )
  ) |> 
    mutate(
      file_name = basename(full_path),
      data = ymd(str_extract(file_name, "[0-9]{8}|[0-9]{4}-[0-9]{2}-[0-9]{2}"))
    ) |> 
    select(data, file_name, full_path) |> 
    arrange(desc(data)) |> 
    filter(
      data <= dataBackup
    ) |> 
    slice_head(n = 1L) %>%
    .$full_path
  
  # Diretorio de recuperacao
  dirRecovery <- str_c(parSys$DirProjetos, "/Recovery/", editDate)
  
  # Cria diretorio com a data
  dir.create(path = dirRecovery, mode = "775", recursive = TRUE, showWarnings = FALSE)
  
  # Descompacta backup
  result <- Unzip(
    zipFile = arquivoBackup,
    exDir = dirRecovery
  )
  
  # Dia da semana
  diaSemana <- lubridate::wday(dataBackup, label = TRUE, abbr = FALSE, locale = "pt_BR.UTF-8")
  
  # Adiciona data
  result <- c(
    list(data = str_c(as.character(dataBackup), " ", diaSemana)), 
    result
  )
  
  # Formata as linhas com alinhamento e cores ANSI via cli
  linhasFormatadas <- paste0(
    cli::col_cyan(cli::style_bold(format(names(result), width = 18))),
    " : ",
    cli::col_white(unlist(result))
  )

  # Exibe o box pronto diretamente no console e segue a execucao
  cli::boxx(
    label = linhasFormatadas,
    header = cli::col_br_cyan(cli::style_bold("Recovery backup")),
    border_style = "round",
    border_col = "cyan",
    padding = c(1L, 2L, 1L, 2L)
  )
  
  # Sai da funcao
  return(invisible())
}
####
## Fim
#
