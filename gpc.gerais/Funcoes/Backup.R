#' @title Gerar o Backup Essencial do Ambiente
#'
#' @usage
#' Backup()
#'
#' @description
#' Compacta em um arquivo zip os scripts, configurações e metadados do ambiente R e dos
#' projetos e copia o arquivo para a pasta de backup dos projetos.
#'
#' @details
#' A busca é recursiva em `/opt/hpc/scripts`, `/opt/hpc/oracle` e
#' `/soft/bdq/link/ufrgs`, por arquivos cujos nomes atendem às expressões regulares
#' de `arquivosBackup` (scripts R, SQL, shell, documentação, configurações e
#' metadados), ignorando maiúsculas e minúsculas. São excluídos os caminhos com
#' `Recovery`, `Share`, `Excluir`, `.Rproj.user` ou `deletar`.
#'
#' Também são incluídos, sem recursão, os executáveis e arquivos de configuração do R
#' em `/opt/hpc/R`, `/opt/hpc/R/rstudio`, `/opt/hpc/R/latest/lib64/R/bin` e os
#' arquivos `.RDS` e de metadados do cache de `gpc.gerais`.
#'
#' O arquivo `Backup_AAAAMMDD.zip` é gravado em `<parSys$DirDados>Backup/` por
#' \code{\link{Zip}} e copiado para `parSys$DirBackupProjetos`, substituindo um
#' arquivo de mesmo nome.
#'
#' @section Estrutura da Função:
#' `r flow_embed(flow_view(Backup, code = FALSE),
#'   "Backup_fluxo")`
#'
#' @section Funções Chamadas:
#' `r flow_embed(flow_view_deps(Backup, max_depth = 2,
#'   show_imports = "packages", lines = FALSE),
#'   "Backup_dependencias")`
#'
#' @returns Valor retornado por \code{\link{Zip}}, invisível.
#'
#' @seealso \code{\link{BackupSetup}}, \code{\link{Recovery}}, \code{\link{Zip}}
#'
#' @references
#' Nenhuma referência verificável identificada.
#'
#' @examples
#' \dontrun{
#' Backup()
#' }
#'
#' @importFrom crayon blue
#' @importFrom magrittr %>%
#' @export
Backup <- function(){
  
  # Padroes dos arquivos incluidos no backup (expressoes regulares ancoradas no fim do nome;
  # a busca ignora maiusculas e minusculas)
  arquivosBackup <- c(
    "^\\.Renviron.*",             # Variaveis de ambiente do R
    "^\\.Rprofile.*",             # Inicializacao do R
    "^Makevars.*",                # Compilacao de codigo C, C++ e Fortran
    ".*\\.R$",                    # Scripts R
    ".*\\.Rmd$",                  # R Markdown
    ".*\\.Rd$",                   # Documentacao (help) do R
    ".*\\.qmd$",                  # Quarto
    ".*\\.md$",                   # Markdown
    ".*\\.c$",                    # Codigo C
    ".*\\.cpp$",                  # Codigo C++ (Rcpp)
    ".*\\.(f|for|f[0-9]{2})$",    # Codigo Fortran
    ".*\\.Rproj$",                # Projetos RStudio
    ".*\\.pdf$",                  # Documentos PDF
    ".*\\.ini$",                  # Arquivos de inicializacao
    ".*\\.conf$",                 # Arquivos de configuracao
    ".*\\.ora$",                  # Configuracoes do Oracle
    ".*\\.docx?$",                # Documentos Word
    ".*\\.xlsx?$",                # Planilhas Excel
    ".*\\.sh$",                   # Shell scripts
    ".*\\.ya?ml$",                # Arquivos YAML
    ".*\\.json$",                 # Arquivos JSON
    ".*\\.sql$",                  # Scripts SQL
    "^hpc_intel_linkage\\.mk$",    # Ligacao com as bibliotecas Intel
    "^DePara.*\\.csv$",           # Tabelas de-para em CSV
    "^MetadadosDatabase\\.RData$", # Metadados do banco de dados
    "^VarPreditivas\\.RDS$"        # Variaveis preditivas da desercao
  )
  
  # Diretorios para busca de arquivos de backup
  caminhosBackup <- c(
    "/opt/hpc/scripts",
    "/opt/hpc/oracle",
    "/soft/bdq/link/ufrgs"
  )
  
  # Inicializa objeto com a lista de arquivos
  listaArquivos <- list.files(
    path = caminhosBackup,
    pattern = paste0(arquivosBackup, collapse = "|"),
    all.files = TRUE,
    recursive = TRUE,
    ignore.case = TRUE,
    full.names = TRUE,
    include.dirs = TRUE
  ) %>%
    grep(
      x = .,
      pattern = "Recovery|Share|Excluir|\\.Rproj.user|deletar",
      ignore.case = FALSE, 
      invert  = TRUE,
      value   = TRUE
    )
  
  # Executaveis e arquivos de configuracao do R, sem recursao
  listaArquivos2 <- list.files(
    path = c(
      "/opt/hpc/R",
      "/opt/hpc/R/rstudio",
      "/opt/hpc/R/latest/lib64/R/bin",
      "/soft/bdq/data/ufrgs/gpc.gerais/Cache"
    ),
    pattern = paste0(
      "^Rscript|^R$|^R_exec$|^Makevars.*|^hpc_intel_linkage.mk$",
      "|^\\.Renviron$|^\\.Rprofile$|.*\\.RDS$|^MetadadosDatabase\\.Rdata$"
    ),  
    all.files = TRUE,
    recursive = FALSE,
    ignore.case = TRUE,
    full.names = TRUE,
    include.dirs = TRUE
  )
  
  # Junta listas
  listaArquivos <- unique(sort(c(listaArquivos, listaArquivos2)))
  
  # Monta nome do arquivo de backup
  zipBackup <- paste0(parSys$DirDados, "Backup/Backup_", format(Sys.time(), '%Y%m%d'), ".zip")
  
  # Compacta backup
  result <- Zip(
    zipFile = zipBackup,
    files = listaArquivos
  )
  
  # Faz copia para backup
  file.copy(
    from = zipBackup,
    to = parSys$DirBackupProjetos,
    overwrite = TRUE,
    copy.mode = TRUE
  )
  
  # Exibe mensagem de processo concluido
  Msg(blue("O Backup foi concluido com sucesso!"), tipo = "print")
  
  # Funcao sem retorno
  return(invisible(result))
}
####
## Fim
#
